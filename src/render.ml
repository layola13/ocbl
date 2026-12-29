(* render.ml — counterpart of upstream bob src/render.rt (4910 lines).
   Path tracer copied from upstream semantics: BVH over triangles,
   Principled-style BSDF (diffuse, GGX specular via Heitz 2018 VNDF
   sampling, metal with Turquin multiple scattering, clearcoat, sheen,
   rough dielectric transmission with exact Fresnel), point/spot/area/
   sun lights with next-event estimation and power-heuristic MIS,
   gradient/physical sky, emission, alpha pass-through, Russian
   roulette after bounce 3, indirect clamp, firefly clamp, ACES/AgX
   filmic tone mapping. spp is NOT capped: any positive sample count
   is honoured exactly. Depends only on Math so build order is safe.
   Also copied: procedural patterns/bump (checker/noise/marble/wood/
   brick/voronoi/wave/stripes/gradient/alpine/ripple; windows/planks/
   grime/finish/wear/photo), HDRI env importance sampling (Env CDF,
   MIS both ways), hair strand BSDF + ribbon segments with own BVH
   (coat generation make_strands/grow copied), SSS random walk
   (Chiang albedo inversion, Lambert exit, pixel footprint gate), edge-aware denoiser
   (firefly prep, albedo-divided NLM passes 1/2/4/8, guide buffers),
   8-wide BVH (collapsed child boxes, nearest-first, scalar lanes).
   Optional extras via side tables (set_material_extras/set_env/
   set_hair/grow_hair/set_denoise/set_images/set_tri_uvs/set_air/
   set_pix_angle/set_threads) so material/scene records are
   unchanged; wiring those setters from scene state is
   blender_common work. Air weather copied: snow/rain particles
   (drift/flake/cover/strew/smear, screen-space, depth-tested
   against per-sample far), ground-blown snow (sweep/streaks),
   lit-fog halo, wet surfaces (puddles/rain rings), HG phase
   (ahead) for flakes. render() forks row workers (Unix.fork,
   workers = cores unless set_threads/BOB_THREADS), parent
   assembles + denoises + strews; per-pixel seeds are chunking
   independent, so parallel output is pixel-identical to serial.
   Emissive-triangle sampling copied (upstream Ctx emit_* table
   built from bvh tris x material emissive, sample_emitter by
   emitted power, one NEE sample at opaque/SSS vertices with
   power-heuristic MIS against BSDF-hit emission, and halo's
   extra emitter lamp). It is ON by default (upstream always
   builds the table); no blender_common change is needed for it
   to light scenes whose mats/extras carry emissive, because
   the table is (re)built lazily from the scene handed to
   trace/render. Optional wiring, next to set_denoise:
     Render.set_emissive_sampling true   (* false = old path:
       emission w=1, no NEE/halo lamp, no extra RNG draws *)
   Lens/DOF copied (upstream Cam aperture/focus, photograph()
   auto-focus/auto-aperture, sample() lens-disc primary rays,
   flake() DOF blur rad/edge/thick). Camera record is unchanged;
   blender_common wiring (camera() must first keep the script's
   aperture=/focus= instead of dropping them, aperture<=0 given
   explicitly = -1 sentinel disabling photo auto-aperture, as
   upstream lang.rt; scene units for both):
     Render.set_lens { Render.aperture = scene.cam_aperture;
                       focus = scene.cam_focus;
                       photo = scene.photo;
                       frames = float_of_int scene.frames }
   placed with the other setters before Render.render (and
   before the exposure-metering trace loop; metering itself
   still traces pinhole rays there -- upstream meter() goes
   through sample() incl. the lens, so for exact metering use
   resolve_lens + lens_ray in that loop, see below). Until
   wired, default_lens (aperture=0, focus=0, photo=false) keeps
   pinhole rays and flake blur=0 exactly as before.
   Room sky (photo studio window, sky() tail + sweep glow),
   ortho camera (Cam::ray/see, flake blur/origin, no lens
   disc) and transparent RGBA (straight alpha: hit-ray mean,
   coverage plane, moment part weighting, no ground/bloom/
   lens) copied round 22; camera record carries ortho_h
   (<=0 perspective) and transparent, framed by
   blender_common frame_camera. *)

open Math

let clamp x lo hi = max lo (min hi x)
let pi = Math.pi
let splat s = v3 s s s
let had a b = v3 (a.x *. b.x) (a.y *. b.y) (a.z *. b.z)
let max_comp a = max a.x (max a.y a.z)
let lum a = 0.2126 *. a.x +. 0.7152 *. a.y +. 0.0722 *. a.z
let lerpv a b t = add a (mul (sub b a) t)
let pow5 x = let x2 = x *. x in x2 *. x2 *. x

(* Upstream Rng (math.rt): PCG32, with the first 24 dimensions
   of each sample from Owen-scrambled Sobol pairs (Burley 2020)
   after rng_start.  Scalar form of the lane code; the C kernel
   carries the identical stream. *)
type rng = { mutable state : int64; mutable inc : int64;
             mutable key : int32; mutable idx : int32;
             mutable dim : int;
             seeds : int32 array; (* 2 rounds x 8 pairs x 3 *)
             now : int32 array }  (* 2 x 8, bytes swapped *)
let hash32 x =
  let x = Int32.logxor x (Int32.shift_right_logical x 16) in
  let x = Int32.mul x 0x7feb352dl in
  let x = Int32.logxor x (Int32.shift_right_logical x 15) in
  let x = Int32.mul x 0x846ca68bl in
  Int32.logxor x (Int32.shift_right_logical x 16)
let rng_next_u32 r =
  let old = r.state in
  r.state <- Int64.add (Int64.mul old 6364136223846793005L) r.inc;
  let xorshifted =
    Int64.to_int32
      (Int64.shift_right_logical
         (Int64.logxor (Int64.shift_right_logical old 18) old) 27) in
  let rot = Int64.to_int (Int64.shift_right_logical old 59) in
  if rot = 0 then xorshifted
  else Int32.logor (Int32.shift_right_logical xorshifted rot)
                   (Int32.shift_left xorshifted (32 - rot))
let rng_init r seed stream =
  r.state <- 0L;
  r.inc <- Int64.logor (Int64.shift_left stream 1) 1L;
  r.key <- Int64.to_int32
             (Int64.logxor seed (Int64.shift_right_logical seed 32));
  r.idx <- 0l; r.dim <- 24;
  for q = 0 to 1 do
    for i = 0 to 7 do
      let d = Int32.of_int (q * 16 + i * 2) in
      let ps = hash32 (Int32.logxor r.key (hash32 d)) in
      let b = (q * 8 + i) * 3 in
      r.seeds.(b) <- ps;
      r.seeds.(b + 1) <- hash32 ps;
      r.seeds.(b + 2) <- hash32 (Int32.logxor ps 0x5bd1e995l)
    done
  done;
  ignore (rng_next_u32 r);
  r.state <- Int64.add r.state seed;
  ignore (rng_next_u32 r)
let rng_new seed stream =
  let r = { state = 0L; inc = 1L; key = 0l; idx = 0l; dim = 24;
            seeds = Array.make 48 0l; now = Array.make 16 0l } in
  rng_init r seed stream; r
(* per-pixel rng, upstream render_row:
   Rng::new(seed * 0x9E3779B97F4A7C15 ^ at, at + 1) *)
let rng_pixel seed at =
  rng_new (Int64.logxor
             (Int64.mul (Int64.of_int seed) 0x9E3779B97F4A7C15L)
             (Int64.of_int at))
          (Int64.of_int (at + 1))
let rng_pixel64 seed64 at =
  rng_new (Int64.logxor
             (Int64.mul seed64 0x9E3779B97F4A7C15L)
             (Int64.of_int at))
          (Int64.of_int (at + 1))
let rng_of_seed seed =
  rng_new (Int64.of_int seed) (Int64.of_int (seed + 1))
let rev32 x =
  let x = Int32.logor (Int32.shift_left x 16)
                      (Int32.shift_right_logical x 16) in
  let x = Int32.logor (Int32.shift_left (Int32.logand x 0x00ff00ffl) 8)
                      (Int32.shift_right_logical
                         (Int32.logand x 0xff00ff00l) 8) in
  let x = Int32.logor (Int32.shift_left (Int32.logand x 0x0f0f0f0fl) 4)
                      (Int32.shift_right_logical
                         (Int32.logand x 0xf0f0f0f0l) 4) in
  let x = Int32.logor (Int32.shift_left (Int32.logand x 0x33333333l) 2)
                      (Int32.shift_right_logical
                         (Int32.logand x 0xccccccccl) 2) in
  Int32.logor (Int32.shift_left (Int32.logand x 0x55555555l) 1)
              (Int32.shift_right_logical
                 (Int32.logand x 0xaaaaaaaal) 1)
let rng_start r i = r.idx <- rev32 (Int32.of_int i); r.dim <- 0
let lk v seed =
  let v = Int32.add v seed in
  let v = Int32.logxor v (Int32.mul v 0x6c50b47cl) in
  let v = Int32.logxor v (Int32.mul v 0xb82f1e52l) in
  let v = Int32.logxor v (Int32.mul v 0xc7afe638l) in
  let v = Int32.logxor v (Int32.mul v 0x8d22f6e6l) in
  let swap v n m =
    Int32.logor (Int32.shift_left (Int32.logand v m) n)
                (Int32.logand (Int32.shift_right_logical v n) m) in
  swap (swap (swap v 1 0x55555555l) 2 0x33333333l) 4 0x0f0f0f0fl
let swap_bytes x =
  Int32.logor (Int32.shift_left x 24)
    (Int32.logor
       (Int32.shift_left (Int32.logand x 0x0000ff00l) 8)
       (Int32.logor
          (Int32.shift_right_logical (Int32.logand x 0x00ff0000l) 8)
          (Int32.shift_right_logical x 24)))
let rng_round r k =
  let up y n m =
    Int32.logxor y (Int32.logand (Int32.shift_right_logical y n) m) in
  for i = 0 to 7 do
    let b = ((k mod 2) * 8 + i) * 3 in
    let z = swap_bytes (lk r.idx r.seeds.(b)) in
    let y = up (up (up (up (up z 1 0x55555555l) 2 0x33333333l)
                        4 0x0f0f0f0fl) 8 0x00ff00ffl) 16 0xffffffffl in
    r.now.(i) <- lk z r.seeds.(b + 1);
    r.now.(8 + i) <- lk y r.seeds.(b + 2)
  done
let rng_f r =
  let d = r.dim in
  let u =
    if d < 24 then begin
      if d mod 16 = 0 then rng_round r (d / 16);
      r.dim <- d + 1;
      swap_bytes r.now.((d mod 2) * 8 + (d / 2 mod 8))
    end else rng_next_u32 r in
  (* unsigned u32 as float, upstream Real(u) * 2^-32 *)
  let f = Int32.to_float u in
  (if f < 0. then f +. 4294967296. else f) *. 2.3283064365386963e-10

(* ------------------------------------------------------------------ geometry *)

type tri = { p0 : v3; e1 : v3; e2 : v3; n0 : v3; n1 : v3; n2 : v3; mat : int }

let tri_of_verts a b c mat =
  let e1 = sub b a and e2 = sub c a in
  let n = norm (cross e1 e2) in
  { p0 = a; e1; e2; n0 = n; n1 = n; n2 = n; mat }

type bvh_node =
  | Leaf of int * int (* start, count into order *)
  | Node of v3 * v3 * bvh_node * bvh_node

(* 8-wide BVH (upstream Wide): each wide node holds up to 8 child
   boxes collapsed from the binary tree; leaves are quads of <=4 tris.
   Scalar lanes here (no SIMD in OCaml), same hit semantics, children
   visited nearest-first. Hot-path layout is precomputed flat in
   build_bvh so intersect() chases no records/tuples and allocates
   nothing per ray: tri_flat holds p0/e1/e2 (9 floats) per tri in
   leaf (order) sequence; box_flat holds 8 child boxes (6 floats
   lo/hi each) per wide node; kid_code per child is 0 = empty,
   >0 = wide node (code-1), <0 = leaf starting at -code-1 in
   order sequence with kid_count tris. *)
type wide_kid = WNode of int | WLeaf of int * int | WEmpty
type wide_node = { wboxes : (v3 * v3) array; wkids : wide_kid array }
(* C AVX kernel (src/bvh_kernel.c): exact double quad lanes +
   f32x8 box tests, same hit semantics as the scalar bodies
   below (kept as *_scalar). Handle freed with the bvh record. *)
external bvh_register :
  float array -> float array -> int array -> int array ->
  int array -> int -> int
  = "caml_bvh_register_bc" "caml_bvh_register"
external bvh_release : int -> unit = "caml_bvh_release"
external bvh_caps : unit -> int = "caml_bvh_caps"
external bvh_build_c :
  float array -> int ->
  int array * float array * float array * int array * int array
  = "caml_bvh_build"
external bvh_intersect : int -> float array -> float array -> int
  = "caml_bvh_intersect" [@@noalloc]
external bvh_occluded : int -> float array -> bool
  = "caml_bvh_occluded" [@@noalloc]
type bvh_kernel = { k : int }
let kernel_ray = Array.make 7 0.
let kernel_out = Array.make 3 0.

type bvh = { tris : tri array; order : int array; root : bvh_node option;
             wides : wide_node array;
             tri_flat : float array; box_flat : float array;
             kid_code : int array; kid_count : int array;
             kernel : bvh_kernel }

let tri_bounds t =
  let b = add t.p0 t.e1 and c = add t.p0 t.e2 in
  (vmin t.p0 (vmin b c), vmax t.p0 (vmax b c))

let build_bvh_ocaml tris =
  let n = Array.length tris in
  let order = Array.init n (fun i -> i) in
  (* flat bounds/centroids once: the recursive build and its sort
     comparator allocate no v3 records (was tri_bounds/centroid
     per comparison, ~11ms on a 1k-tri scene vs oracle ~1.7ms) *)
  let bnd = Array.create_float (n * 6) in
  for i = 0 to n - 1 do
    let t = tris.(i) in
    let bx = t.p0.x +. t.e1.x and by = t.p0.y +. t.e1.y
    and bz = t.p0.z +. t.e1.z in
    let cx = t.p0.x +. t.e2.x and cy = t.p0.y +. t.e2.y
    and cz = t.p0.z +. t.e2.z in
    let b = i * 6 in
    bnd.(b) <- min t.p0.x (min bx cx);
    bnd.(b+1) <- min t.p0.y (min by cy);
    bnd.(b+2) <- min t.p0.z (min bz cz);
    bnd.(b+3) <- max t.p0.x (max bx cx);
    bnd.(b+4) <- max t.p0.y (max by cy);
    bnd.(b+5) <- max t.p0.z (max bz cz);
  done;
  (* binned SAH build (upstream Bvh::build): 12 bins per axis
     over box middles, leaf when count<=4 or no split beats
     1.2x leaf cost at count<=16, depth cap 40 then median.
     Median-split trees visited far more nodes in trace. *)
  let area6 mnx mny mnz mxx mxy mxz =
    let dx = mxx -. mnx and dy = mxy -. mny and dz = mxz -. mnz in
    if dx < 0. then 0. else 2. *. (dx *. dy +. dy *. dz +. dz *. dx) in
  let rec build lo hi deep =
    let count = hi - lo in
    if count <= 4 then Leaf (lo, count)
    else begin
      let mnx = ref 1e30 and mny = ref 1e30 and mnz = ref 1e30 in
      let mxx = ref (-1e30) and mxy = ref (-1e30)
      and mxz = ref (-1e30) in
      let cmnx = ref 1e30 and cmny = ref 1e30 and cmnz = ref 1e30 in
      let cmxx = ref (-1e30) and cmxy = ref (-1e30)
      and cmxz = ref (-1e30) in
      for k = lo to hi - 1 do
        let b = order.(k) * 6 in
        if bnd.(b) < !mnx then mnx := bnd.(b);
        if bnd.(b+1) < !mny then mny := bnd.(b+1);
        if bnd.(b+2) < !mnz then mnz := bnd.(b+2);
        if bnd.(b+3) > !mxx then mxx := bnd.(b+3);
        if bnd.(b+4) > !mxy then mxy := bnd.(b+4);
        if bnd.(b+5) > !mxz then mxz := bnd.(b+5);
        let cx = (bnd.(b) +. bnd.(b+3)) *. 0.5 in
        let cy = (bnd.(b+1) +. bnd.(b+4)) *. 0.5 in
        let cz = (bnd.(b+2) +. bnd.(b+5)) *. 0.5 in
        if cx < !cmnx then cmnx := cx;
        if cy < !cmny then cmny := cy;
        if cz < !cmnz then cmnz := cz;
        if cx > !cmxx then cmxx := cx;
        if cy > !cmxy then cmxy := cy;
        if cz > !cmxz then cmxz := cz
      done;
      let nb = 12 in
      let bins = Array.make (nb * 3 * 6) 0. in
      let counts = Array.make (nb * 3) 0 in
      for i = 0 to nb * 3 - 1 do
        bins.(i*6) <- 1e30; bins.(i*6+1) <- 1e30;
        bins.(i*6+2) <- 1e30; bins.(i*6+3) <- -1e30;
        bins.(i*6+4) <- -1e30; bins.(i*6+5) <- -1e30
      done;
      let scale axis =
        let ext = (if axis = 0 then !cmxx -. !cmnx
                   else if axis = 1 then !cmxy -. !cmny
                   else !cmxz -. !cmnz) in
        if ext > 1e-12 then float_of_int nb /. ext else 0. in
      let scales = [| scale 0; scale 1; scale 2 |] in
      let cmns = [| !cmnx; !cmny; !cmnz |] in
      let bin_of b axis =
        let c = (bnd.(b + axis) +. bnd.(b + 3 + axis)) *. 0.5 in
        let v = int_of_float ((c -. cmns.(axis)) *. scales.(axis)) in
        if v < 0 then 0 else if v > nb - 1 then nb - 1 else v in
      for k = lo to hi - 1 do
        let b = order.(k) * 6 in
        for axis = 0 to 2 do
          let bi = axis * nb + bin_of b axis in
          counts.(bi) <- counts.(bi) + 1;
          let bb = bi * 6 in
          if bnd.(b) < bins.(bb) then bins.(bb) <- bnd.(b);
          if bnd.(b+1) < bins.(bb+1) then bins.(bb+1) <- bnd.(b+1);
          if bnd.(b+2) < bins.(bb+2) then bins.(bb+2) <- bnd.(b+2);
          if bnd.(b+3) > bins.(bb+3) then bins.(bb+3) <- bnd.(b+3);
          if bnd.(b+4) > bins.(bb+4) then bins.(bb+4) <- bnd.(b+4);
          if bnd.(b+5) > bins.(bb+5) then bins.(bb+5) <- bnd.(b+5)
        done
      done;
      let best_cost = ref 1e300 in
      let best_axis = ref 0 and best_split = ref 0 in
      for axis = 0 to 2 do
        let first = axis * nb in
        (* tail boxes: bin i..nb-1 *)
        let tail = Array.make ((nb + 1) * 6) 0. in
        for a = 0 to 2 do
          tail.(nb*6 + a) <- 1e30; tail.(nb*6 + 3 + a) <- -1e30
        done;
        for i = nb - 1 downto 0 do
          let bb = (first + i) * 6 and tb = i * 6
          and tn = (i + 1) * 6 in
          for a = 0 to 2 do
            tail.(tb + a) <- min bins.(bb + a) tail.(tn + a);
            tail.(tb + 3 + a) <- max bins.(bb + 3 + a)
                                    tail.(tn + 3 + a)
          done
        done;
        let pmnx = ref 1e30 and pmny = ref 1e30
        and pmnz = ref 1e30 in
        let pmxx = ref (-1e30) and pmxy = ref (-1e30)
        and pmxz = ref (-1e30) in
        let some = ref 0 in
        for split = 1 to nb - 1 do
          let bi = first + split - 1 in
          some := !some + counts.(bi);
          if counts.(bi) > 0 && !some < count then begin
            let bb = bi * 6 in
            if bins.(bb) < !pmnx then pmnx := bins.(bb);
            if bins.(bb+1) < !pmny then pmny := bins.(bb+1);
            if bins.(bb+2) < !pmnz then pmnz := bins.(bb+2);
            if bins.(bb+3) > !pmxx then pmxx := bins.(bb+3);
            if bins.(bb+4) > !pmxy then pmxy := bins.(bb+4);
            if bins.(bb+5) > !pmxz then pmxz := bins.(bb+5);
            let tb = split * 6 in
            let cost =
              area6 !pmnx !pmny !pmnz !pmxx !pmxy !pmxz
                *. float_of_int !some
              +. area6 tail.(tb) tail.(tb+1) tail.(tb+2)
                   tail.(tb+3) tail.(tb+4) tail.(tb+5)
                 *. float_of_int (count - !some) in
            if cost < !best_cost then begin
              best_cost := cost;
              best_axis := axis;
              best_split := split
            end
          end
        done
      done;
      let leaf_cost =
        area6 !mnx !mny !mnz !mxx !mxy !mxz
        *. float_of_int count in
      let same = !best_cost >= 1e299 in
      if (same || !best_cost >= leaf_cost *. 1.2) && count <= 16
      then Leaf (lo, count)
      else begin
        let mid = ref lo in
        if same || deep >= 40 then mid := (lo + hi) / 2
        else begin
          let i = ref lo and j = ref hi in
          while !i < !j do
            let b = order.(!i) * 6 in
            let c = (bnd.(b + !best_axis)
                     +. bnd.(b + 3 + !best_axis)) *. 0.5 in
            if (c -. cmns.(!best_axis)) *. scales.(!best_axis)
               < float_of_int !best_split
            then incr i
            else begin
              decr j;
              let tmp = order.(!i) in
              order.(!i) <- order.(!j);
              order.(!j) <- tmp
            end
          done;
          mid := !i;
          if !mid <= lo || !mid >= hi then mid := (lo + hi) / 2
        end;
        Node (v3 !mnx !mny !mnz, v3 !mxx !mxy !mxz,
              build lo !mid (deep + 1),
              build !mid hi (deep + 1))
      end
    end in
  let root = if n = 0 then None else Some (build 0 n 0) in
  let bounds_of = function
    | Node (lo, hi, _, _) -> (lo, hi)
    | Leaf (start, count) ->
      let mnx = ref 1e30 and mny = ref 1e30 and mnz = ref 1e30 in
      let mxx = ref (-1e30) and mxy = ref (-1e30)
      and mxz = ref (-1e30) in
      for k = start to start + count - 1 do
        let b = order.(k) * 6 in
        if bnd.(b) < !mnx then mnx := bnd.(b);
        if bnd.(b+1) < !mny then mny := bnd.(b+1);
        if bnd.(b+2) < !mnz then mnz := bnd.(b+2);
        if bnd.(b+3) > !mxx then mxx := bnd.(b+3);
        if bnd.(b+4) > !mxy then mxy := bnd.(b+4);
        if bnd.(b+5) > !mxz then mxz := bnd.(b+5)
      done;
      (v3 !mnx !mny !mnz, v3 !mxx !mxy !mxz) in
  (* widen into a growable array (was list append + of_list per
     node, O(nw^2)); frontier expansion picks the largest-area
     internal child, upstream widen() shape (hair C build does
     the same), not the first node *)
  let wides_cap = ref 64 in
  let wides_arr = ref (Array.make !wides_cap
    { wboxes = [||]; wkids = [||] }) in
  let wides_n = ref 0 in
  let rec widen node =
    let frontier = Array.make 8 node in
    let fn = ref 1 in
    let expanding = ref true in
    while !expanding && !fn < 8 do
      let k = ref (-1) and most = ref (-1.) in
      for j = 0 to !fn - 1 do
        match frontier.(j) with
        | Node (lo, hi, _, _) ->
          let area = area6 lo.x lo.y lo.z hi.x hi.y hi.z in
          if area > !most then begin most := area; k := j end
        | Leaf _ -> ()
      done;
      if !k < 0 then expanding := false
      else (match frontier.(!k) with
        | Node (_, _, l, r) ->
          frontier.(!k) <- l;
          frontier.(!fn) <- r;
          incr fn
        | Leaf _ -> expanding := false)
    done;
    if !wides_n >= !wides_cap then begin
      let na = Array.make (!wides_cap * 2)
          { wboxes = [||]; wkids = [||] } in
      Array.blit !wides_arr 0 na 0 !wides_n;
      wides_arr := na;
      wides_cap := !wides_cap * 2
    end;
    let idx = !wides_n in
    incr wides_n;
    let boxes = Array.make 8 (v3 1e30 1e30 1e30, v3 (-1e30) (-1e30) (-1e30)) in
    let kids = Array.make 8 WEmpty in
    for i = 0 to !fn - 1 do
      let nd = frontier.(i) in
      boxes.(i) <- bounds_of nd;
      kids.(i) <- (match nd with
        | Leaf (start, count) -> WLeaf (start, count)
        | Node _ -> WNode (widen nd))
    done;
    !wides_arr.(idx) <- { wboxes = boxes; wkids = kids };
    idx in
  (match root with Some r -> ignore (widen r) | None -> ());
  let wides = Array.sub !wides_arr 0 !wides_n in
  let nw = Array.length wides in
  let tri_flat = Array.make (n * 9) 0. in
  for k = 0 to n - 1 do
    let t = tris.(order.(k)) and b = k * 9 in
    tri_flat.(b) <- t.p0.x; tri_flat.(b+1) <- t.p0.y;
    tri_flat.(b+2) <- t.p0.z; tri_flat.(b+3) <- t.e1.x;
    tri_flat.(b+4) <- t.e1.y; tri_flat.(b+5) <- t.e1.z;
    tri_flat.(b+6) <- t.e2.x; tri_flat.(b+7) <- t.e2.y;
    tri_flat.(b+8) <- t.e2.z
  done;
  let box_flat = Array.make (nw * 48) 0.
  and kid_code = Array.make (nw * 8) 0
  and kid_count = Array.make (nw * 8) 0 in
  for wi = 0 to nw - 1 do
    let wn = wides.(wi) in
    for i = 0 to 7 do
      let (lo, hi) = wn.wboxes.(i) and b = wi * 48 + i * 6 in
      box_flat.(b) <- lo.x; box_flat.(b+1) <- lo.y;
      box_flat.(b+2) <- lo.z; box_flat.(b+3) <- hi.x;
      box_flat.(b+4) <- hi.y; box_flat.(b+5) <- hi.z;
      (match wn.wkids.(i) with
       | WEmpty -> ()
       | WNode c -> kid_code.(wi * 8 + i) <- c + 1
       | WLeaf (start, count) ->
         kid_code.(wi * 8 + i) <- -(start + 1);
         kid_count.(wi * 8 + i) <- count)
    done
  done;
  let kernel =
    let h = { k = bvh_register tri_flat box_flat kid_code
                    kid_count order 0 } in
    Gc.finalise (fun h -> bvh_release h.k) h; h in
  { tris; order; root; wides; tri_flat; box_flat; kid_code;
    kid_count; kernel }

(* C build (bvh_kernel.c caml_bvh_build): identical SAH/widen,
   same order/tables; root/wides records are build-internal
   (nothing reads them) and stay empty on this path.
   BOB_BVH_BUILD_OCAML=1 keeps the OCaml build for checks. *)
let build_bvh tris =
  if Sys.getenv_opt "BOB_BVH_BUILD_OCAML" = Some "1"
  then build_bvh_ocaml tris
  else begin
    let n = Array.length tris in
    let tri_in = Array.create_float (n * 9) in
    for k = 0 to n - 1 do
      let t = tris.(k) and b = k * 9 in
      tri_in.(b) <- t.p0.x; tri_in.(b+1) <- t.p0.y;
      tri_in.(b+2) <- t.p0.z; tri_in.(b+3) <- t.e1.x;
      tri_in.(b+4) <- t.e1.y; tri_in.(b+5) <- t.e1.z;
      tri_in.(b+6) <- t.e2.x; tri_in.(b+7) <- t.e2.y;
      tri_in.(b+8) <- t.e2.z
    done;
    let (order, tri_flat, box_flat, kid_code, kid_count) =
      bvh_build_c tri_in n in
    let kernel =
      let h = { k = bvh_register tri_flat box_flat kid_code
                      kid_count order 0 } in
      Gc.finalise (fun h -> bvh_release h.k) h; h in
    { tris; order; root = None; wides = [||]; tri_flat; box_flat;
      kid_code; kid_count; kernel }
  end

let ray_box_t lo hi o invd tmax =
  let axis o d mn mx t0 t1 =
    let ta = (mn -. o) *. d and tb = (mx -. o) *. d in
    let (ta, tb) = if ta > tb then (tb, ta) else (ta, tb) in
    (max t0 ta, min t1 tb) in
  let (t0, t1) = axis o.x invd.x lo.x hi.x 0. tmax in
  if t1 < t0 then None
  else
    let (t0, t1) = axis o.y invd.y lo.y hi.y t0 t1 in
    if t1 < t0 then None
    else
      let (t0, t1) = axis o.z invd.z lo.z hi.z t0 t1 in
      if t1 < t0 then None else Some t0

let ray_box lo hi o invd tmax =
  match ray_box_t lo hi o invd tmax with Some _ -> true | None -> false

(* Moller-Trumbore, upstream hit semantics: t in (1e-9, tmax) *)
let ray_tri t o d =
  let p = cross d t.e2 in
  let det = dot t.e1 p in
  if abs_float det < 1e-14 then None
  else
    let inv = 1. /. det in
    let tv = sub o t.p0 in
    let u = dot tv p *. inv in
    if u < 0. || u > 1. then None
    else
      let q = cross tv t.e1 in
      let v = dot d q *. inv in
      if v < 0. || u +. v > 1. then None
      else
        let tt = dot t.e2 q *. inv in
        if tt <= 1e-9 then None else Some (tt, u, v)

type hit = { t : float; u : float; v : float; tri : int }

(* wide traversal: 8 child boxes tested per node, nearest first.
   Scalar lanes over the flat precomputed tables (tri_flat/box_flat/
   kid_code): same visit order and same float arithmetic as the
   record form, but no per-ray allocation -- stack and hit lanes
   are module scratch, grown once and reused. intersect is not
   reentrant (nothing it calls traces), and render() workers are
   forked processes, so one scratch per process is safe, like the
   guide/flake globals below. Box slab test selects lo/hi by the
   sign of 1/d instead of swapping a tuple: identical t0/t1 for
   finite 1/d; for a ray parallel to a face through its plane it
   may accept a box the tuple form culled (never culls one it
   accepted), so coplanar-parallel hits are found, not lost. *)
let trav_stack_t = ref (Array.make 128 0.)
let trav_stack_k = ref (Array.make 128 0) (* kid_code *)
let trav_stack_c = ref (Array.make 128 0) (* leaf count *)
let trav_hit_t = Array.make 8 0.
let trav_hit_k = Array.make 8 0
let trav_hit_c = Array.make 8 0
let trav_f = Array.make 3 0. (* best, hit u, hit v *)
let trav_i = Array.make 2 0 (* sp, hit tri or -1 *)

(* Stack capacity: the binary tree splits by count, so depth is
   log2(n/4)+1 and pending siblings <= 7 per wide level; 1024
   slots cover any scene that fits in memory. Ensured once, then
   the traversal runs on local array values with unsafe lanes
   (every index is bounded by construction: k<n tris, child
   i<8 of a real wide node, sp<capacity, nh<8). *)
let trav_ensure () =
  if Array.length !trav_stack_t < 1024 then begin
    trav_stack_t := Array.make 1024 0.;
    trav_stack_k := Array.make 1024 0;
    trav_stack_c := Array.make 1024 0
  end

let intersect_scalar bvh o d tmax =
  if Array.length bvh.kid_code = 0 then None
  else begin
    let ox = o.x and oy = o.y and oz = o.z in
    let dx = d.x and dy = d.y and dz = d.z in
    let idx_ = 1. /. dx and idy = 1. /. dy and idz = 1. /. dz in
    let tf = bvh.tri_flat and bf = bvh.box_flat in
    let kc = bvh.kid_code and kn = bvh.kid_count in
    trav_ensure ();
    let stack_t = !trav_stack_t and stack_k = !trav_stack_k
    and stack_c = !trav_stack_c in
    trav_f.(0) <- tmax; trav_i.(1) <- -1;
    stack_t.(0) <- 0.; stack_k.(0) <- 1;
    stack_c.(0) <- 0; trav_i.(0) <- 1;
    while trav_i.(0) > 0 do
      trav_i.(0) <- trav_i.(0) - 1;
      let sp = trav_i.(0) in
      let tn = Array.unsafe_get stack_t sp and code = Array.unsafe_get stack_k sp in
      if tn < trav_f.(0) then
        if code < 0 then begin
          let start = -code - 1 in
          let count = Array.unsafe_get stack_c sp in
          for k = start to start + count - 1 do
            let b = k * 9 in
            (* ray_tri scalar-expanded on flat lanes, identical
               arithmetic: p0 tf b..b+2, e1 b+3..b+5, e2 b+6..b+8 *)
            let e2x = Array.unsafe_get tf (b+6) and e2y = Array.unsafe_get tf (b+7) and e2z = Array.unsafe_get tf (b+8) in
            let px = dy *. e2z -. dz *. e2y
            and py = dz *. e2x -. dx *. e2z
            and pz = dx *. e2y -. dy *. e2x in
            let det = Array.unsafe_get tf (b+3) *. px +. Array.unsafe_get tf (b+4) *. py
                      +. Array.unsafe_get tf (b+5) *. pz in
            if abs_float det >= 1e-14 then begin
              let inv = 1. /. det in
              let tvx = ox -. Array.unsafe_get tf (b) and tvy = oy -. Array.unsafe_get tf (b+1)
              and tvz = oz -. Array.unsafe_get tf (b+2) in
              let u = (tvx *. px +. tvy *. py +. tvz *. pz) *. inv in
              if u >= 0. && u <= 1. then begin
                let qx = tvy *. Array.unsafe_get tf (b+5) -. tvz *. Array.unsafe_get tf (b+4)
                and qy = tvz *. Array.unsafe_get tf (b+3) -. tvx *. Array.unsafe_get tf (b+5)
                and qz = tvx *. Array.unsafe_get tf (b+4) -. tvy *. Array.unsafe_get tf (b+3) in
                let v = (dx *. qx +. dy *. qy +. dz *. qz) *. inv in
                if v >= 0. && u +. v <= 1. then begin
                  let tt = (e2x *. qx +. e2y *. qy +. e2z *. qz)
                           *. inv in
                  if tt > 1e-9 && tt < trav_f.(0) then begin
                    trav_f.(0) <- tt; trav_f.(1) <- u;
                    trav_f.(2) <- v; trav_i.(1) <- Array.unsafe_get bvh.order k
                  end
                end
              end
            end
          done
        end else if code > 0 then begin
          let wi = code - 1 in
          let bb = wi * 48 and kb = wi * 8 in
          let nh = ref 0 in
          for i = 0 to 7 do
            let code = Array.unsafe_get kc (kb + i) in
            if code <> 0 then begin
              let b = bb + i * 6 in
              let tax = (Array.unsafe_get bf (b) -. ox) *. idx_
              and tbx = (Array.unsafe_get bf (b+3) -. ox) *. idx_ in
              let t0 = max 0. (if idx_ >= 0. then tax else tbx)
              and t1 = min trav_f.(0)
                         (if idx_ >= 0. then tbx else tax) in
              if t1 >= t0 then begin
                let tay = (Array.unsafe_get bf (b+1) -. oy) *. idy
                and tby = (Array.unsafe_get bf (b+4) -. oy) *. idy in
                let t0 = max t0 (if idy >= 0. then tay else tby)
                and t1 = min t1 (if idy >= 0. then tby else tay) in
                if t1 >= t0 then begin
                  let taz = (Array.unsafe_get bf (b+2) -. oz) *. idz
                  and tbz = (Array.unsafe_get bf (b+5) -. oz) *. idz in
                  let t0 = max t0 (if idz >= 0. then taz else tbz)
                  and t1 = min t1 (if idz >= 0. then tbz else taz) in
                  if t1 >= t0 then begin
                    trav_hit_t.(!nh) <- t0;
                    trav_hit_k.(!nh) <- code;
                    trav_hit_c.(!nh) <- Array.unsafe_get kn (kb + i);
                    incr nh
                  end
                end
              end
            end
          done;
          (* nearest first: stable insertion sort by tn (hits were
             consed in reverse index order before the stable
             List.sort; equal tn keeps higher index first), then
             push far-to-near so the stack head is nearest *)
          for i = 1 to !nh - 1 do
            let tt = trav_hit_t.(i) and kk = trav_hit_k.(i)
            and cc = trav_hit_c.(i) in
            let j = ref (i - 1) in
            while !j >= 0 && trav_hit_t.(!j) > tt do
              trav_hit_t.(!j + 1) <- trav_hit_t.(!j);
              trav_hit_k.(!j + 1) <- trav_hit_k.(!j);
              trav_hit_c.(!j + 1) <- trav_hit_c.(!j);
              decr j
            done;
            trav_hit_t.(!j + 1) <- tt; trav_hit_k.(!j + 1) <- kk;
            trav_hit_c.(!j + 1) <- cc
          done;
          let i = ref 0 in
          while !i < !nh do
            let j = ref !i in
            while !j + 1 < !nh && trav_hit_t.(!j + 1) = trav_hit_t.(!i) do
              incr j
            done;
            let a = ref !i and b = ref !j in
            while !a < !b do
              let kk = trav_hit_k.(!a) and cc = trav_hit_c.(!a) in
              trav_hit_k.(!a) <- trav_hit_k.(!b);
              trav_hit_c.(!a) <- trav_hit_c.(!b);
              trav_hit_k.(!b) <- kk; trav_hit_c.(!b) <- cc;
              incr a; decr b
            done;
            i := !j + 1
          done;
          for i = !nh - 1 downto 0 do
            let sp = trav_i.(0) in
            Array.unsafe_set stack_t sp trav_hit_t.(i);
            Array.unsafe_set stack_k sp trav_hit_k.(i);
            Array.unsafe_set stack_c sp trav_hit_c.(i);
            trav_i.(0) <- sp + 1
          done
        end
    done;
    if trav_i.(1) < 0 then None
    else Some { t = trav_f.(0); u = trav_f.(1); v = trav_f.(2);
                tri = trav_i.(1) }
  end

(* Any-hit occlusion over the same flat tables: first tri with
   t in (1e-9, tmax) ends the walk, no nearest sort, no hit
   record. For callers that only ask whether something is there
   (flake hiding, photograph focus grid). Same scratch as
   intersect; never nested inside it. *)
let occluded_scalar bvh o d tmax =
  if Array.length bvh.kid_code = 0 then false
  else begin
    let ox = o.x and oy = o.y and oz = o.z in
    let dx = d.x and dy = d.y and dz = d.z in
    let idx_ = 1. /. dx and idy = 1. /. dy and idz = 1. /. dz in
    let tf = bvh.tri_flat and bf = bvh.box_flat in
    let kc = bvh.kid_code and kn = bvh.kid_count in
    trav_ensure ();
    let stack_k = !trav_stack_k and stack_c = !trav_stack_c in
    stack_k.(0) <- 1; stack_c.(0) <- 0; trav_i.(0) <- 1;
    let found = ref false in
    while trav_i.(0) > 0 && not !found do
      trav_i.(0) <- trav_i.(0) - 1;
      let sp = trav_i.(0) in
      let code = Array.unsafe_get stack_k sp in
      if code < 0 then begin
        let start = -code - 1 in
        let count = Array.unsafe_get stack_c sp in
        let k = ref start in
        while !k < start + count && not !found do
          let b = !k * 9 in
          let e2x = Array.unsafe_get tf (b+6) and e2y = Array.unsafe_get tf (b+7) and e2z = Array.unsafe_get tf (b+8) in
          let px = dy *. e2z -. dz *. e2y
          and py = dz *. e2x -. dx *. e2z
          and pz = dx *. e2y -. dy *. e2x in
          let det = Array.unsafe_get tf (b+3) *. px +. Array.unsafe_get tf (b+4) *. py
                    +. Array.unsafe_get tf (b+5) *. pz in
          if abs_float det >= 1e-14 then begin
            let inv = 1. /. det in
            let tvx = ox -. Array.unsafe_get tf (b) and tvy = oy -. Array.unsafe_get tf (b+1)
            and tvz = oz -. Array.unsafe_get tf (b+2) in
            let u = (tvx *. px +. tvy *. py +. tvz *. pz) *. inv in
            if u >= 0. && u <= 1. then begin
              let qx = tvy *. Array.unsafe_get tf (b+5) -. tvz *. Array.unsafe_get tf (b+4)
              and qy = tvz *. Array.unsafe_get tf (b+3) -. tvx *. Array.unsafe_get tf (b+5)
              and qz = tvx *. Array.unsafe_get tf (b+4) -. tvy *. Array.unsafe_get tf (b+3) in
              let v = (dx *. qx +. dy *. qy +. dz *. qz) *. inv in
              if v >= 0. && u +. v <= 1. then begin
                let tt = (e2x *. qx +. e2y *. qy +. e2z *. qz)
                         *. inv in
                if tt > 1e-9 && tt < tmax then found := true
              end
            end
          end;
          incr k
        done
      end else if code > 0 then begin
        let wi = code - 1 in
        let bb = wi * 48 and kb = wi * 8 in
        for i = 0 to 7 do
          let code = Array.unsafe_get kc (kb + i) in
          if code <> 0 then begin
            let b = bb + i * 6 in
            let tax = (Array.unsafe_get bf (b) -. ox) *. idx_
            and tbx = (Array.unsafe_get bf (b+3) -. ox) *. idx_ in
            let t0 = max 0. (if idx_ >= 0. then tax else tbx)
            and t1 = min tmax (if idx_ >= 0. then tbx else tax) in
            if t1 >= t0 then begin
              let tay = (Array.unsafe_get bf (b+1) -. oy) *. idy
              and tby = (Array.unsafe_get bf (b+4) -. oy) *. idy in
              let t0 = max t0 (if idy >= 0. then tay else tby)
              and t1 = min t1 (if idy >= 0. then tby else tay) in
              if t1 >= t0 then begin
                let taz = (Array.unsafe_get bf (b+2) -. oz) *. idz
                and tbz = (Array.unsafe_get bf (b+5) -. oz) *. idz in
                let t0 = max t0 (if idz >= 0. then taz else tbz)
                and t1 = min t1 (if idz >= 0. then tbz else taz) in
                if t1 >= t0 then begin
                  let sp = trav_i.(0) in
                  Array.unsafe_set stack_k sp code;
                  Array.unsafe_set stack_c sp
                    (Array.unsafe_get kn (kb + i));
                  trav_i.(0) <- sp + 1
                end
              end
            end
          end
        done
      end
    done;
    !found
  end

(* ------------------------------------------------------------------ material *)

type material = {
  base : v3; metallic : float; rough : float; transmission : float;
  ior : float; clearcoat : float; sheen : float; emit : v3;
  alpha : float; depth : float; (* absorption depth, 0 = none *)
  cc_a : float; (* clearcoat GGX alpha, upstream Mat.cc_a *)
  sss_w : float; (* per-pixel SSS weight map value, 1 = full *)
}


let intersect bvh o d tmax =
  if Array.length bvh.kid_code = 0 then None
  else begin
    kernel_ray.(0) <- o.x; kernel_ray.(1) <- o.y;
    kernel_ray.(2) <- o.z; kernel_ray.(3) <- d.x;
    kernel_ray.(4) <- d.y; kernel_ray.(5) <- d.z;
    kernel_ray.(6) <- tmax;
    let prim = bvh_intersect bvh.kernel.k kernel_ray kernel_out in
    if prim < 0 then None
    else Some { t = kernel_out.(0); u = kernel_out.(1);
                v = kernel_out.(2); tri = prim }
  end

let occluded bvh o d tmax =
  if Array.length bvh.kid_code = 0 then false
  else begin
    kernel_ray.(0) <- o.x; kernel_ray.(1) <- o.y;
    kernel_ray.(2) <- o.z; kernel_ray.(3) <- d.x;
    kernel_ray.(4) <- d.y; kernel_ray.(5) <- d.z;
    kernel_ray.(6) <- tmax;
    bvh_occluded bvh.kernel.k kernel_ray
  end
let default_material = {
  base = splat 0.8; metallic = 0.; rough = 0.5; transmission = 0.;
  ior = 1.45; clearcoat = 0.; sheen = 0.; emit = zero; alpha = 1.; depth = 0.;
  cc_a = 0.0025; sss_w = 1.;
}

(* upstream head_on: reflectance of a non-metal head on, by ior *)
let head_on ior =
  let i = max ior 1. in
  let r = (i -. 1.) /. (i +. 1.) in
  max (min (1.186 *. r *. r) 0.04) (r *. r)

(* upstream schlick *)
let schlick f0 c me =
  let k = pow5 (1. -. clamp c 0. 1.) in
  add f0 (mul (sub (splat (min (50. *. max_comp f0 +. me) 1.)) f0) k)

(* upstream fresnel_dielectric: eta = n_t / n_i, exact unpolarised *)
let fresnel_dielectric cos_i eta =
  let c = clamp cos_i 0. 1. in
  let s2 = 1. -. c *. c in
  let st2 = s2 /. (eta *. eta) in
  if st2 >= 1. then 1.
  else
    let ct = sqrt (1. -. st2) in
    let rs = (c -. eta *. ct) /. (c +. eta *. ct) in
    let rp = (eta *. c -. ct) /. (eta *. c +. ct) in
    0.5 *. (rs *. rs +. rp *. rp)

(* upstream medium/absorb: Beer-Lambert c^(t/depth) *)
let absorb m t =
  if m.depth > 0. && m.transmission > 0. then
    let e = t /. m.depth in
    let c = vmax m.base (splat 1e-4) in
    v3 (c.x ** e) (c.y ** e) (c.z ** e)
  else splat 1.

(* upstream onb (Duff et al. branchless) *)
let onb n =
  let sign = if n.z >= 0. then 1. else -1. in
  let a = -1. /. (sign +. n.z) in
  let b = n.x *. n.y *. a in
  (v3 (1. +. sign *. n.x *. n.x *. a) (sign *. b) (-.sign *. n.x),
   v3 b (sign +. n.y *. n.y *. a) (-.n.y))

(* scalar lanes, identical arithmetic to onb+norm form *)
let cosine_sample n r1 r2 =
  let phi = 2. *. pi *. r1 in
  let r = sqrt r2 in
  let sign = if n.z >= 0. then 1. else -1. in
  let a = -1. /. (sign +. n.z) in
  let b = n.x *. n.y *. a in
  let tx = 1. +. sign *. n.x *. n.x *. a
  and ty = sign *. b and tz = -.sign *. n.x in
  let bx = b and by = sign +. n.y *. n.y *. a and bz = -.n.y in
  let rc = r *. cos phi and rs = r *. sin phi
  and sz = sqrt (1. -. r2) in
  let x = tx *. rc +. bx *. rs +. n.x *. sz
  and y = ty *. rc +. by *. rs +. n.y *. sz
  and z = tz *. rc +. bz *. rs +. n.z *. sz in
  let l = sqrt (x *. x +. y *. y +. z *. z) in
  if l < 1e-300 then zero
  else let il = 1. /. l in v3 (x *. il) (y *. il) (z *. il)

let ggx_d nh a =
  let a2 = a *. a in
  let d = nh *. nh *. (a2 -. 1.) +. 1. in
  a2 /. (pi *. d *. d)

let smith_g1 nv a =
  let a2 = a *. a in
  2. *. nv /. (nv +. sqrt (a2 +. (1. -. a2) *. nv *. nv))

(* upstream fresnel_metal: conductor Fresnel from reflectivity
   r and edge tint g (Gulbrandsen 2014), verbatim *)
let fresnel_metal c r g =
  let r = clamp r 0. 0.99 in
  let sr = sqrt r in
  let n = g *. (1. -. r) /. (1. +. r)
          +. (1. -. g) *. (1. +. sr) /. (1. -. sr) in
  let k2 = max (((n +. 1.) *. (n +. 1.) *. r
                 -. (n -. 1.) *. (n -. 1.)) /. (1. -. r)) 0. in
  let c2 = c *. c in
  let s2 = 1. -. c2 in
  let t0 = n *. n -. k2 -. s2 in
  let ab = sqrt (t0 *. t0 +. 4. *. n *. n *. k2) in
  let a = sqrt (max (0.5 *. (ab +. t0)) 0.) in
  let t1 = ab +. c2 in
  let t2 = 2. *. a *. c in
  let rs = (t1 -. t2) /. (t1 +. t2) in
  let t3 = c2 *. ab +. s2 *. s2 in
  let t4 = t2 *. s2 in
  0.5 *. rs *. (1. +. (t3 -. t4) /. (t3 +. t4))

(* Metal preset edge tints (upstream lang.rt preset(), round
   20): blender_common.ml mat_preset now carries the preset
   edge (and explicit edge=) into material_extra.edge, which
   always wins (trace_ocaml sets current_edge from it; the C
   kernel reads it from the blob). This signature recovery is
   only a fallback for paths that build a material without
   extras; its limits: an explicit material matching a preset
   signature gains its edge there.
   Anisotropy/brush still has no field: labelled residual. *)
let preset_edge_of_raw (m : material) =
  if m.metallic <> 1. then zero
  else if m.base.x = 0.91 && m.base.y = 0.92 && m.base.z = 0.92
          && (m.rough = 0.2 || m.rough = 0.05 || m.rough = 0.35)
  then v3 0.97 0.979 0.988 (* aluminum *)
  else if m.base.x = 0.75 && m.base.y = 0.76 && m.base.z = 0.78
          && m.rough = 0.05
  then v3 0.571 0.556 0.688 (* chrome *)
  else if m.base.x = 0.75 && m.base.y = 0.76 && m.base.z = 0.78
          && (m.rough = 0.2 || m.rough = 0.35)
  then v3 0.577 0.54 0.579 (* steel/brushed/metal *)
  else if m.rough = 0.2 && m.base.x = 1.0 && m.base.y = 0.78
          && m.base.z = 0.34
  then v3 0.998 0.981 0.751 (* gold *)
  else if m.rough = 0.2 && m.base.x = 0.89 && m.base.y = 0.72
          && m.base.z = 0.42
  then v3 0.988 0.976 0.843 (* brass *)
  else if m.rough = 0.25 && m.base.x = 0.95 && m.base.y = 0.64
          && m.base.z = 0.54
  then v3 0.996 0.957 0.823 (* copper *)
  else zero
(* edge tint of the vertex being shaded (upstream Mat.edge);
   set by trace_ocaml at each accepted hit, read by
   eval_opaque_s. Non-reentrant like eval_scratch. *)
let current_edge = ref zero
(* upstream Mat.asp/bt of the vertex being shaded (round 21):
   asp<1 selects anisotropic GGX; bt is the brush rough
   direction before projection, zero = default frame. Set by
   trace_ocaml at each accepted hit from material_at's result,
   read by eval_opaque_s and the BSDF sample. *)
let current_asp = ref 1.
let current_bt = ref zero
(* upstream brush_frame verbatim *)
let brush_frame n bt =
  let c = cross (v3 0. 0. 1.) n in
  let t = add c (mul (v3 0.3 0. 0.)
                   (max (1. -. len c *. 5.) 0.)) in
  let bp = sub bt (mul n (dot bt n)) in
  let t = if len bp > 1e-9 then bp else t in
  let t = norm (sub t (mul n (dot t n))) in
  (t, cross n t)
(* upstream aniso_dg verbatim: D(h) and Smith G1(v) with
   alphas a/asp along t and a*asp along b *)
let aniso_dg n h v a asp bt =
  let (t, b) = brush_frame n bt in
  let ax = min (a /. asp) 1. and ay = a *. asp in
  let hx = dot h t /. ax and hy = dot h b /. ay
  and hz = dot n h in
  let k = hx *. hx +. hy *. hy +. hz *. hz in
  let vz = dot n v in
  let vx = dot v t *. ax and vy = dot v b *. ay in
  (1. /. (pi *. ax *. ay *. k *. k +. 1e-30),
   2. *. vz /. (vz +. sqrt (vx *. vx +. vy *. vy +. vz *. vz)))

(* upstream eval_opaque: BSDF value * cos, plus (half, specular pdf part).
   Anisotropic GGX when current_asp<1 (upstream asp/bt).
   Scalar lanes:
   identical float arithmetic/order to the v3 form, one result
   allocation instead of ~15 intermediate v3s. *)
(* Per-material derived values (head_on, f0, cap, a=rough^2, f0
   luminance), cached on physical identity of the material record:
   hits on the same material repeat constantly. Identical values. *)
let mat_derived = Array.make 7 0.
let mat_derived_for : material option ref = ref None
let fill_mat_derived m =
  match !mat_derived_for with
  | Some cm when cm == m -> ()
  | _ ->
    let hd = head_on m.ior in
    let f0x = hd +. (m.base.x -. hd) *. m.metallic
    and f0y = hd +. (m.base.y -. hd) *. m.metallic
    and f0z = hd +. (m.base.z -. hd) *. m.metallic in
    mat_derived.(0) <- hd;
    mat_derived.(1) <- f0x; mat_derived.(2) <- f0y;
    mat_derived.(3) <- f0z;
    mat_derived.(4) <- min (50. *. max f0x (max f0y f0z)
                            +. m.metallic) 1.;
    mat_derived.(5) <- m.rough *. m.rough;
    mat_derived.(6) <- 0.2126 *. f0x +. 0.7152 *. f0y
                       +. 0.0722 *. f0z;
    mat_derived_for := Some m

(* scratch result: f xyz, h xyz, spec_pdf. Non-reentrant like
   kernel_ray (trace is already non-reentrant). *)
let eval_scratch = Array.make 7 0.
let eval_opaque_s m n wo wi =
  let nl = n.x *. wi.x +. n.y *. wi.y +. n.z *. wi.z
  and nv = n.x *. wo.x +. n.y *. wo.y +. n.z *. wo.z in
  if nl <= 0. || nv <= 0. then begin
    eval_scratch.(0) <- 0.; eval_scratch.(1) <- 0.;
    eval_scratch.(2) <- 0.; eval_scratch.(3) <- n.x;
    eval_scratch.(4) <- n.y; eval_scratch.(5) <- n.z;
    eval_scratch.(6) <- 0.
  end
  else
    let hx = wo.x +. wi.x and hy = wo.y +. wi.y
    and hz = wo.z +. wi.z in
    let hl = sqrt (hx *. hx +. hy *. hy +. hz *. hz) in
    let (hx, hy, hz) =
      if hl < 1e-300 then (0., 0., 0.)
      else let il = 1. /. hl in (hx *. il, hy *. il, hz *. il) in
    let nh = max (n.x *. hx +. n.y *. hy +. n.z *. hz) 0. in
    let vh = max (wo.x *. hx +. wo.y *. hy +. wo.z *. hz) 0. in
    fill_mat_derived m;
    let a = mat_derived.(5) in
    let f0x = mat_derived.(1) and f0y = mat_derived.(2)
    and f0z = mat_derived.(3) in
    let cap = mat_derived.(4) in
    let sk = pow5 (1. -. clamp vh 0. 1.) in
    let fx0 = f0x +. (cap -. f0x) *. sk
    and fy0 = f0y +. (cap -. f0y) *. sk
    and fz0 = f0z +. (cap -. f0z) *. sk in
    let (fx, fy, fz) =
      if m.metallic <= 0. || max_comp !current_edge <= 0.
      then (fx0, fy0, fz0)
      else begin
        (* upstream: schlick(splat(f0), vh, metallic) lerped by
           metallic toward fresnel_metal(vh, base, edge) *)
        let hd = mat_derived.(0) in
        let cap0 = min (50. *. hd +. m.metallic) 1. in
        let gx = hd +. (cap0 -. hd) *. sk in
        let me = m.metallic and e = !current_edge in
        (gx +. (fresnel_metal vh m.base.x e.x -. gx) *. me,
         gx +. (fresnel_metal vh m.base.y e.y -. gx) *. me,
         gx +. (fresnel_metal vh m.base.z e.z -. gx) *. me)
      end in
    let (d, gi, go) =
      if !current_asp < 1. then
        let (d, go) = aniso_dg n (v3 hx hy hz) wo a
                        !current_asp !current_bt in
        (d, snd (aniso_dg n (v3 hx hy hz) wi a
                    !current_asp !current_bt), go)
      else (ggx_d nh a, smith_g1 nl a, smith_g1 nv a) in
    let sk2 = d *. (gi *. go) /. (4. *. nv *. nl +. 1e-12) in
    let spx0 = fx *. sk2 and spy0 = fy *. sk2 and spz0 = fz *. sk2 in
    let (spx, spy, spz) =
      if m.metallic <= 0. then (spx0, spy0, spz0)
      else begin
      (* Turquin 2019 multiple scattering compensation *)
      let r = m.rough in
      let q c0 c1 c2 = c0 +. nv *. (c1 +. nv *. c2) in
      let e = clamp (1. -. r *. r *. (q 2.297 (-5.805) 2.597
                        +. r *. (q (-4.639) 16.53 (-8.45)
                        +. r *. q 2.77 (-10.374) 5.775))) 0.25 1. in
      let ke = 1. /. e -. 1. in
      (spx0 *. (1. +. f0x *. ke), spy0 *. (1. +. f0y *. ke),
       spz0 *. (1. +. f0z *. ke))
      end in
    let km = 1. -. m.metallic in
    let ipi = 1. /. pi in
    let dfx0 = m.base.x *. ((1. -. fx) *. km) *. ipi
    and dfy0 = m.base.y *. ((1. -. fy) *. km) *. ipi
    and dfz0 = m.base.z *. ((1. -. fz) *. km) *. ipi in
    let (dfx, dfy, dfz) =
      if m.sheen <= 0. then (dfx0, dfy0, dfz0)
      else begin
      (* Estevez-Kulla fuzz, alpha 0.5 *)
      let s = (1. -. nh *. nh) /. (pi *. (nl +. nv -. nl *. nv)) in
      let ks = s *. m.sheen *. 0.45 in
      (dfx0 +. (m.base.x +. (1. -. m.base.x) *. 0.1) *. ks,
       dfy0 +. (m.base.y +. (1. -. m.base.y) *. 0.1) *. ks,
       dfz0 +. (m.base.z +. (1. -. m.base.z) *. 0.1) *. ks)
      end in
    let ox0 = (dfx +. spx) *. nl
    and oy0 = (dfy +. spy) *. nl
    and oz0 = (dfz +. spz) *. nl in
    let (ox, oy, oz) =
      if m.clearcoat <= 0. then (ox0, oy0, oz0)
      else begin
      let ac = m.cc_a in
      let fc = 0.04 +. 0.96 *. pow5 (1. -. vh) in
      let dc = ggx_d nh ac in
      let gc = smith_g1 nl ac *. smith_g1 nv ac in
      let kk = 1. -. fc *. m.clearcoat in
      let cc = m.clearcoat *. fc *. dc *. gc
               /. (4. *. nv *. nl +. 1e-12) *. nl in
      (ox0 *. kk +. cc, oy0 *. kk +. cc, oz0 *. kk +. cc)
      end in
    eval_scratch.(0) <- ox; eval_scratch.(1) <- oy;
    eval_scratch.(2) <- oz; eval_scratch.(3) <- hx;
    eval_scratch.(4) <- hy; eval_scratch.(5) <- hz;
    eval_scratch.(6) <- d *. go /. (4. *. max nv 1e-6)

(* upstream lobe_probs, scalar f0 luminance *)
let lobe_scratch = Array.make 3 0.
let lobe_probs_s m nv =
  fill_mat_derived m;
  let f0 = mat_derived.(6) in
  let fw = pow5 (1. -. clamp nv 0. 1.) in
  let ws = f0 +. (1. -. f0) *. fw in
  let wd = (1. -. m.metallic) *. lum m.base in
  let wc = m.clearcoat *. (0.04 +. 0.96 *. fw) in
  let ps = clamp (ws /. (ws +. wd +. wc +. 1e-6)) 0.1 0.95 in
  let pc = if m.clearcoat > 0.
           then clamp (wc /. (ws +. wd +. wc +. 1e-6)) 0.05 0.5 else 0. in
  let pd = max (1. -. ps -. pc) 0. in
  lobe_scratch.(0) <- pd; lobe_scratch.(1) <- ps;
  lobe_scratch.(2) <- pc

let ggx_pdf n wo h a =
  let nv = max (dot n wo) 1e-6 in
  ggx_d (max (dot n h) 0.) a *. smith_g1 nv a /. (4. *. nv)

(* upstream ggx_sample_vndf: Heitz 2018 visible normals.
   Scalar lanes, identical arithmetic to the v3 form. *)
let ggx_sample_vndf n (t, b) wo a ay u1 u2 =
  let vx = a *. (wo.x *. t.x +. wo.y *. t.y +. wo.z *. t.z)
  and vy = ay *. (wo.x *. b.x +. wo.y *. b.y +. wo.z *. b.z)
  and vz = max (wo.x *. n.x +. wo.y *. n.y +. wo.z *. n.z) 1e-6 in
  let vl = sqrt (vx *. vx +. vy *. vy +. vz *. vz) in
  let (vx, vy, vz) =
    if vl < 1e-300 then (0., 0., 0.)
    else let il = 1. /. vl in (vx *. il, vy *. il, vz *. il) in
  let l2 = vx *. vx +. vy *. vy in
  let (t1x, t1y, t1z) =
    if l2 > 0. then
      let il = 1. /. sqrt l2 in (-.vy *. il, vx *. il, 0. *. il)
    else (1., 0., 0.) in
  let t2x = vy *. t1z -. vz *. t1y
  and t2y = vz *. t1x -. vx *. t1z
  and t2z = vx *. t1y -. vy *. t1x in
  let r = sqrt u1 in
  let phi = 2. *. pi *. u2 in
  let p1 = r *. cos phi in
  let s = 0.5 *. (1. +. vz) in
  let p2 = (1. -. s) *. sqrt (max (1. -. p1 *. p1) 0.)
           +. s *. r *. sin phi in
  let nhz0 = sqrt (max (1. -. p1 *. p1 -. p2 *. p2) 0.) in
  let nhx = t1x *. p1 +. t2x *. p2 +. vx *. nhz0
  and nhy = t1y *. p1 +. t2y *. p2 +. vy *. nhz0
  and nhz = t1z *. p1 +. t2z *. p2 +. vz *. nhz0 in
  let nex = a *. nhx and ney = ay *. nhy and nez = max nhz 0. in
  let nel = sqrt (nex *. nex +. ney *. ney +. nez *. nez) in
  let (nex, ney, nez) =
    if nel < 1e-300 then (0., 0., 0.)
    else let il = 1. /. nel in (nex *. il, ney *. il, nez *. il) in
  let x = t.x *. nex +. b.x *. ney +. n.x *. nez
  and y = t.y *. nex +. b.y *. ney +. n.y *. nez
  and z = t.z *. nex +. b.z *. ney +. n.z *. nez in
  let l = sqrt (x *. x +. y *. y +. z *. z) in
  if l < 1e-300 then zero
  else let il = 1. /. l in v3 (x *. il) (y *. il) (z *. il)

let ggx_sample_vndf_n n wo a ay u1 u2 =
  let sign = if n.z >= 0. then 1. else -1. in
  let oa = -1. /. (sign +. n.z) in
  let ob = n.x *. n.y *. oa in
  let t = v3 (1. +. sign *. n.x *. n.x *. oa) (sign *. ob)
             (-.sign *. n.x) in
  let b = v3 ob (sign +. n.y *. n.y *. oa) (-.n.y) in
  let vx = a *. (wo.x *. t.x +. wo.y *. t.y +. wo.z *. t.z)
  and vy = ay *. (wo.x *. b.x +. wo.y *. b.y +. wo.z *. b.z)
  and vz = max (wo.x *. n.x +. wo.y *. n.y +. wo.z *. n.z) 1e-6 in
  let vl = sqrt (vx *. vx +. vy *. vy +. vz *. vz) in
  let (vx, vy, vz) =
    if vl < 1e-300 then (0., 0., 0.)
    else let il = 1. /. vl in (vx *. il, vy *. il, vz *. il) in
  let l2 = vx *. vx +. vy *. vy in
  let (t1x, t1y, t1z) =
    if l2 > 0. then
      let il = 1. /. sqrt l2 in (-.vy *. il, vx *. il, 0. *. il)
    else (1., 0., 0.) in
  let t2x = vy *. t1z -. vz *. t1y
  and t2y = vz *. t1x -. vx *. t1z
  and t2z = vx *. t1y -. vy *. t1x in
  let r = sqrt u1 in
  let phi = 2. *. pi *. u2 in
  let p1 = r *. cos phi in
  let s = 0.5 *. (1. +. vz) in
  let p2 = (1. -. s) *. sqrt (max (1. -. p1 *. p1) 0.)
           +. s *. r *. sin phi in
  let nhz0 = sqrt (max (1. -. p1 *. p1 -. p2 *. p2) 0.) in
  let nhx = t1x *. p1 +. t2x *. p2 +. vx *. nhz0
  and nhy = t1y *. p1 +. t2y *. p2 +. vy *. nhz0
  and nhz = t1z *. p1 +. t2z *. p2 +. vz *. nhz0 in
  let nex = a *. nhx and ney = ay *. nhy and nez = max nhz 0. in
  let nel = sqrt (nex *. nex +. ney *. ney +. nez *. nez) in
  let (nex, ney, nez) =
    if nel < 1e-300 then (0., 0., 0.)
    else let il = 1. /. nel in (nex *. il, ney *. il, nez *. il) in
  let x = t.x *. nex +. b.x *. ney +. n.x *. nez
  and y = t.y *. nex +. b.y *. ney +. n.y *. nez
  and z = t.z *. nex +. b.z *. ney +. n.z *. nez in
  let l = sqrt (x *. x +. y *. y +. z *. z) in
  if l < 1e-300 then zero
  else let il = 1. /. l in v3 (x *. il) (y *. il) (z *. il)

let pdf_opaque_s m n wo wi pd ps pc =
  let nl = n.x *. wi.x +. n.y *. wi.y +. n.z *. wi.z in
  if nl <= 0. then 0.
  else
    let p = pd *. nl /. pi +. ps *. eval_scratch.(6) in
    if pc > 0. then
      p +. pc *. ggx_pdf n wo
        (v3 eval_scratch.(3) eval_scratch.(4) eval_scratch.(5)) m.cc_a
    else p

(* allocating wrappers, same values (kept for non-hot callers) *)
let eval_opaque m n wo wi =
  eval_opaque_s m n wo wi;
  (v3 eval_scratch.(0) eval_scratch.(1) eval_scratch.(2),
   (v3 eval_scratch.(3) eval_scratch.(4) eval_scratch.(5),
    eval_scratch.(6)))
let lobe_probs m nv =
  lobe_probs_s m nv;
  (lobe_scratch.(0), lobe_scratch.(1), lobe_scratch.(2))
let pdf_opaque m n wo wi (pd, ps, pc) (h, spec_pdf) =
  let nl = dot n wi in
  if nl <= 0. then 0.
  else
    let p = pd *. nl /. pi +. ps *. spec_pdf in
    if pc > 0. then p +. pc *. ggx_pdf n wo h m.cc_a else p

let power_heuristic a b =
  let a2 = a *. a and b2 = b *. b in
  if a2 +. b2 <= 0. then 1. else a2 /. (a2 +. b2)

let smooth_t t = t *. t *. (3. -. 2. *. t)
let smooth_step a b x =
  let t = clamp ((x -. a) /. (b -. a)) 0. 1. in smooth_t t
(* ---- procedural patterns / bump (upstream hash3..eval_material) ---- *)
let hash3 x y z =
  let h = ref (Int64.logxor (Int64.mul (Int64.of_int x) 73856093L)
                 (Int64.logxor (Int64.mul (Int64.of_int y) 19349663L)
                    (Int64.mul (Int64.of_int z) 83492791L))) in
  let mix () =
    h := Int64.logxor !h (Int64.shift_right_logical !h 33) in
  mix (); h := Int64.mul !h 0xff51afd7ed558ccdL; mix ();
  h := Int64.mul !h 0xc4ceb9fe1a85ec53L; mix ();
  float_of_int (Int64.to_int (Int64.logand !h 0xFFFFFFL)) /. 16777216.

let value_noise p =
  let xi = floor p.x and yi = floor p.y and zi = floor p.z in
  let tx = p.x -. xi and ty = p.y -. yi and tz = p.z -. zi in
  let fx = smooth_t tx and fy = smooth_t ty and fz = smooth_t tz in
  let x = int_of_float xi and y = int_of_float yi and z = int_of_float zi in
  let c000 = hash3 x y z and c100 = hash3 (x+1) y z in
  let c010 = hash3 x (y+1) z and c110 = hash3 (x+1) (y+1) z in
  let c001 = hash3 x y (z+1) and c101 = hash3 (x+1) y (z+1) in
  let c011 = hash3 x (y+1) (z+1) and c111 = hash3 (x+1) (y+1) (z+1) in
  let k1 = c100 -. c000 and k2 = c010 -. c000 and k3 = c001 -. c000 in
  let k4 = c110 -. c010 -. k1 and k5 = c011 -. c001 -. k2 in
  let k6 = c101 -. c001 -. k1 in
  let k7 = c111 -. c011 -. c101 +. c001 -. k4 in
  let v = c000 +. k1*.fx +. k2*.fy +. k3*.fz +. k4*.fx*.fy
          +. k5*.fy*.fz +. k6*.fz*.fx +. k7*.fx*.fy*.fz in
  let g = v3 (6.*.tx*.(1.-.tx)*.(k1 +. k4*.fy +. k6*.fz +. k7*.fy*.fz))
             (6.*.ty*.(1.-.ty)*.(k2 +. k4*.fx +. k5*.fz +. k7*.fx*.fz))
             (6.*.tz*.(1.-.tz)*.(k3 +. k5*.fy +. k6*.fx +. k7*.fx*.fy)) in
  (v, g)

let fbm_d p oct =
  let s = ref 0. and g = ref zero and a = ref 0.5 and f = ref 1. in
  let q = ref p in
  for _ = 1 to oct do
    let (v, dv) = value_noise !q in
    s := !s +. !a *. v; g := add !g (mul dv (!a *. !f));
    q := add (mul !q 2.03) (v3 1.7 9.2 3.1);
    a := !a *. 0.5; f := !f *. 2.03
  done;
  let k = 1. /. (1. -. 2. *. !a) in
  (!s *. k, mul !g k)

let fbm p oct = fst (fbm_d p oct)

let voronoi p =
  let xi = int_of_float (floor p.x) and yi = int_of_float (floor p.y)
  and zi = int_of_float (floor p.z) in
  let best = ref 1e9 in
  for i = 0 to 26 do
    let cx = xi + i/9 - 1 and cy = yi + i/3 mod 3 - 1 and cz = zi + i mod 3 - 1 in
    let fp = v3 (float_of_int cx +. hash3 cx cy cz)
                (float_of_int cy +. hash3 cy cz (cx+7))
                (float_of_int cz +. hash3 cz cx (cy+13)) in
    best := min !best (len2 (sub fp p))
  done;
  min (sqrt !best) 1.

let mortar q =
  let row = floor q.z in
  let off = if int_of_float row mod 2 = 0 then 0. else 0.5 in
  let bx = q.x *. 0.5 +. off and by = q.y *. 0.5 +. off in
  let m = 0.06 in
  bx -. floor bx < m || q.z -. row < m *. 2.
  || (by -. floor by < m && abs_float q.y > 1e-9)

let pattern_at p scale n brick =
  let q = add (mul p scale) (splat 1.234e-4) in
  let q = if brick then { q with z = q.z *. 1.6 } else q in
  let f x nv = if brick && abs_float nv > 0.99999 && x -. floor x < 2.5e-4
               then x +. 0.5 else x in
  v3 (f q.x n.x) (f q.y n.y) (f q.z n.z)

(* shader kinds, upstream mesh.rt SH_* *)
let sh_checker = 1 and sh_noise = 2 and sh_marble = 3 and sh_wood = 4
let sh_gradient = 5 and sh_brick = 6 and sh_voronoi = 7 and sh_wave = 8
let sh_stripes = 9 and sh_alpine = 10 and sh_windows = 11 and sh_ripple = 12
(* procedural interior materials (all procedural, no images):
   fabric weave / brushed metal / tile+grout / leather cells /
   carpet pile / wall paint.  pattern() returns the color2 mix
   s in [0,1]; eval_pattern derives roughness variation and
   bump-normal perturbation from the same field. *)
let sh_fabric = 13 and sh_brushed = 14 and sh_tile = 15
let sh_leather = 16 and sh_carpet = 17 and sh_paint = 18
(* interior material library v2, all procedural:
   19 herringbone 20 plank 21 rattan 22 travertine
   23 microcement 24 artpaint 25 slab 26 linen 27 sheer
   28 blinds 29 carpet_pattern 30 fluted 31 mirror
   32 glaze 33 leaf 34 paper 35 acrylic 36 screen
   37 lacquer 38 wallpanel 39 boucle *)
let sh_herringbone = 19 and sh_plank = 20 and sh_rattan = 21
let sh_travertine = 22 and sh_microcement = 23 and sh_artpaint = 24
let sh_slab = 25 and sh_linen = 26 and sh_sheer = 27
let sh_blinds = 28 and sh_carpet_pattern = 29 and sh_fluted = 30
let sh_mirror = 31 and sh_glaze = 32 and sh_leaf = 33
let sh_paper = 34 and sh_acrylic = 35 and sh_screen = 36
let sh_lacquer = 37 and sh_wallpanel = 38 and sh_boucle = 39
let sh_tvimage = 40 and sh_fruit = 41 and sh_petal = 42
let sh_enamel = 43 and sh_bluewhite = 44 and sh_dragon = 45

let pattern kind p scale far =
  let q = add (mul p scale) (splat 1.234e-4) in
  if kind = sh_checker then
    let s = int_of_float (floor q.x +. floor q.y +. floor q.z) in
    if ((s mod 2) + 2) mod 2 = 0 then 0. else 1.
  else if kind = sh_noise then fbm q 5
  else if kind = sh_marble then
    let t = q.x *. 0.6 +. q.z *. 0.4 +. 6. *. fbm (mul q 0.8) 6 in
    (1. -. abs_float (sin t)) ** 6. *. 0.85 +. 0.15 *. fbm (mul q 3.) 3
  else if kind = sh_wood then
    let r = sqrt ((q.y +. 3.7) ** 2. +. (q.z *. 1.6 +. 2.3) ** 2.)
            +. 0.8 *. fbm (had q (v3 0.35 0.7 0.7)) 3 in
    let f = r *. 8. in
    let ring = f -. floor f in
    let late = ring ** 3. *. smooth_step 1. 0.9 ring
               *. (0.4 +. 0.6 *. hash3 (int_of_float (floor f)) 5 9) in
    if far then 0.75 *. late +. 0.16
    else
      let fibre = fst (value_noise (had q (v3 0.8 24. 24.))) *. 0.6
                  +. fst (value_noise (had q (v3 2. 80. 80.))) *. 0.4 in
      let pore = smooth_step 0.7 0.85
                   (fst (value_noise (had q (v3 7. 130. 130.)))) in
      clamp (0.75 *. late +. 0.55 *. (fibre -. 0.25) +. 0.3 *. pore) 0. 1.
  else if kind = sh_brick then
    if mortar q then 1. else 0.15 *. fbm (mul q 3.) 3
  else if kind = sh_voronoi then voronoi q
  else if kind = sh_wave then
    0.5 +. 0.5 *. sin (q.x *. 2. +. 2. *. fbm (mul q 0.5) 3)
  else if kind = sh_stripes then
    let s = int_of_float (floor q.z) in
    if ((s mod 2) + 2) mod 2 = 0 then 0. else 1.
  else if kind = sh_fabric then
    (* plain weave: warp/weft threads on all three axis pairs,
       plus fibre noise; s peaks on thread crowns *)
    let tw a b = 0.5 +. 0.5 *. sin (6.2831853 *. a)
                       *. sin (6.2831853 *. b) in
    let w = max (tw q.x q.y) (max (tw q.x q.z) (tw q.y q.z)) in
    clamp (0.25 +. 0.75 *. w
           +. 0.25 *. (fbm (mul q 0.35) 3 -. 0.5)) 0. 1.
  else if kind = sh_brushed then
    (* anisotropic streaks: noise stretched along x *)
    clamp (fbm (v3 (q.x *. 0.04) (q.y *. 6.) (q.z *. 6.)) 4
           *. 0.85 +. 0.3 *. fbm (mul q 0.5) 2) 0. 1.
  else if kind = sh_tile then
    (* tile grid + grout: s=1 on grout lines (any axis pair),
       per-tile tone hash + glaze noise inside *)
    let fr a = a -. floor a in
    let g a = min (fr a) (1. -. fr a) in
    let grout = min (g q.x) (min (g q.y) (g q.z)) in
    if grout < 0.035 then 1.
    else
      let tone = hash3 (int_of_float (floor q.x))
                       (int_of_float (floor q.y))
                       (int_of_float (floor q.z)) in
      clamp (0.08 +. 0.22 *. tone
             +. 0.18 *. fbm (mul q 4.) 3) 0. 1.
  else if kind = sh_leather then
    (* pebbled cells: voronoi distance = creases between grains *)
    let v = voronoi q in
    clamp (smooth_step 0.02 0.30 v *. 0.8
           +. 0.35 *. fbm (mul q 2.5) 3) 0. 1.
  else if kind = sh_carpet then
    (* pile: high-frequency speckle + clumps *)
    let sp = hash3 (int_of_float (floor (q.x *. 3.)))
                   (int_of_float (floor (q.y *. 3.)))
                   (int_of_float (floor (q.z *. 3.))) in
    clamp (0.55 *. fbm q 4 +. 0.45 *. sp) 0. 1.
  else if kind = sh_paint then
    (* wall paint: orange-peel micro noise, low amplitude *)
    clamp (0.35 +. 0.65 *. fbm q 4) 0. 1.
  else if kind = sh_herringbone || kind = sh_plank then
    (* wood floor: plank layout in xy (floors) with joints,
       per-plank tone, grain streaks along plank direction.
       herringbone: diagonal planks alternating direction in
       square cells; plank: straight staggered boards. *)
    let (u, v, tone, joint) =
      if kind = sh_plank then
        let row = floor q.y in
        let off = hash3 (int_of_float row) 7 3 *. 3. in
        let col = floor (q.x *. 0.33 +. off) in
        let fy = q.y -. row in
        let fx = (q.x *. 0.33 +. off) -. col in
        (q.x, q.y, hash3 (int_of_float col) (int_of_float row) 1,
         min (min fy (1. -. fy)) (min fx (1. -. fx) *. 3.))
      else
        let cx = floor q.x and cy = floor q.y in
        let diag = ((int_of_float (cx +. cy)) mod 2 + 2) mod 2 = 0 in
        let a = if diag then q.x +. q.y else q.x -. q.y in
        let b = if diag then q.x -. q.y else q.x +. q.y in
        let strip = floor (b *. 2.) in
        let fb = b *. 2. -. strip in
        let fa = a *. 0.5 -. floor (a *. 0.5) in
        (a, b, hash3 (int_of_float strip) (int_of_float cx)
                     (int_of_float cy),
         min (min fb (1. -. fb)) (min fa (1. -. fa) *. 2.))
    in
    if joint < 0.025 then 0.92
    else
      let grain = 0.5 +. 0.5 *. sin (v *. 55.
                    +. 7. *. fbm (v3 (u *. 0.7) (v *. 3.) q.z) 3) in
      clamp (0.12 +. 0.38 *. tone +. 0.42 *. grain *. grain
             +. 0.18 *. fbm (mul q 6.) 2) 0. 1.
  else if kind = sh_rattan then
    (* cane webbing: over-under weave with dark holes *)
    let w a b = 0.5 +. 0.5 *. sin (6.2831853 *. a)
                      *. sin (6.2831853 *. b) in
    let weave = max (w q.x q.y) (max (w q.x q.z) (w q.y q.z)) in
    let hole = smooth_step 0.18 0.42 weave in
    clamp (0.95 -. 0.75 *. hole
           +. 0.2 *. fbm (mul q 3.) 2) 0. 1.
  else if kind = sh_travertine then
    (* horizontal sedimentary bands + elongated pits *)
    let band = 0.5 +. 0.5 *. sin (q.z *. 9.
                 +. 3. *. fbm (mul q 0.6) 3) in
    let pit = smooth_step 0.72 0.9
                (fst (value_noise (had q (v3 6. 6. 22.)))) in
    clamp (0.18 +. 0.45 *. band +. 0.45 *. pit
           +. 0.2 *. fbm (mul q 2.) 3) 0. 1.
  else if kind = sh_microcement then
    (* large soft trowel mottling, faint arcs *)
    let arc = 0.5 +. 0.5 *. sin (sqrt (q.x *. q.x +. q.y *. q.y)
                                  *. 4. +. 4. *. fbm q 3) in
    clamp (0.22 +. 0.5 *. fbm (mul q 0.55) 4
           +. 0.16 *. arc +. 0.12 *. fbm (mul q 5.) 2) 0. 1.
  else if kind = sh_artpaint then
    (* art paint / stucco: cloudy mottling + mineral speckle *)
    let sp = hash3 (int_of_float (floor (q.x *. 4.)))
                   (int_of_float (floor (q.y *. 4.)))
                   (int_of_float (floor (q.z *. 4.))) in
    clamp (0.15 +. 0.6 *. fbm (mul q 0.8) 4
           +. 0.3 *. smooth_step 0.75 0.95 sp) 0. 1.
  else if kind = sh_slab then
    (* large-format polished slab: thin joints, soft veins *)
    let fr a = a -. floor a in
    let g a = min (fr a) (1. -. fr a) in
    let joint = min (g q.x) (min (g q.y) (g q.z)) in
    if joint < 0.012 then 0.9
    else
      let vein = (1. -. abs_float (sin (q.x *. 0.8 +. q.z *. 0.5
                    +. 5. *. fbm (mul q 0.7) 4))) ** 8. in
      clamp (0.1 +. 0.55 *. vein +. 0.25 *. fbm (mul q 1.5) 3) 0. 1.
  else if kind = sh_linen then
    (* coarse linen: slub yarns, irregular thread thickness *)
    let slub a = 0.5 +. 0.5 *. sin (6.2831853 *. a
                   +. 2.5 *. fbm (mul q 0.4) 2) in
    let w = max (slub q.x *. slub q.y)
              (max (slub q.x *. slub q.z) (slub q.y *. slub q.z)) in
    clamp (0.2 +. 0.65 *. w +. 0.3 *. (fbm (mul q 0.8) 3 -. 0.5)) 0. 1.
  else if kind = sh_sheer then
    (* sheer curtain: fine vertical stripes + weave *)
    let stripe = 0.5 +. 0.5 *. sin (6.2831853 *. q.x *. 2.) in
    clamp (0.25 +. 0.45 *. stripe
           +. 0.3 *. fbm (mul q 2.) 2) 0. 1.
  else if kind = sh_blinds then
    (* venetian slats: horizontal bands, shadowed lower edge *)
    let f = q.z -. floor q.z in
    clamp (0.15 +. 0.75 *. smooth_step 0.0 0.75 f
           +. 0.1 *. fbm (mul q 4.) 2) 0. 1.
  else if kind = sh_carpet_pattern then
    (* geometric carpet: diamond lattice + pile speckle *)
    let d = abs_float (sin (3.14159265 *. (q.x +. q.y)))
            *. abs_float (sin (3.14159265 *. (q.x -. q.y))) in
    let motif = smooth_step 0.55 0.8 d in
    let sp = hash3 (int_of_float (floor (q.x *. 9.)))
                   (int_of_float (floor (q.y *. 9.)))
                   (int_of_float (floor (q.z *. 9.))) in
    clamp (0.12 +. 0.68 *. motif +. 0.25 *. sp) 0. 1.
  else if kind = sh_fluted then
    (* fluted / reeded glass: vertical ribs *)
    let rib = 0.5 +. 0.5 *. sin (6.2831853 *. q.x) in
    clamp (0.15 +. 0.75 *. rib *. rib) 0. 1.
  else if kind = sh_mirror then
    clamp (0.42 +. 0.16 *. fbm (mul q 0.5) 2) 0. 1.
  else if kind = sh_glaze then
    (* ceramic glaze: crackle lines + pooling *)
    let v = voronoi (mul q 1.6) in
    let crack = 1. -. smooth_step 0.0 0.06 v in
    clamp (0.12 +. 0.7 *. crack +. 0.35 *. fbm (mul q 1.2) 3) 0. 1.
  else if kind = sh_leaf then
    (* leaf: mottling + vein streaks *)
    let vein = (1. -. abs_float (sin (q.x *. 14.
                  +. 4. *. fbm (mul q 1.5) 3))) ** 4. in
    clamp (0.2 +. 0.45 *. fbm (mul q 1.8) 4 +. 0.4 *. vein) 0. 1.
  else if kind = sh_paper then
    (* paper / dried flower: fibre speckle *)
    let sp = hash3 (int_of_float (floor (q.x *. 5.)))
                   (int_of_float (floor (q.y *. 5.)))
                   (int_of_float (floor (q.z *. 5.))) in
    clamp (0.3 +. 0.4 *. fbm (mul q 2.) 3
           +. 0.3 *. smooth_step 0.7 0.95 sp) 0. 1.
  else if kind = sh_acrylic then
    let swirl = 0.5 +. 0.5 *. sin (q.x *. 2. +. q.y *. 1.4
                  +. 5. *. fbm (mul q 0.6) 3) in
    clamp (0.2 +. 0.55 *. swirl) 0. 1.
  else if kind = sh_screen then
    (* display: pixel grid *)
    let fr a = a -. floor a in
    let g a = min (fr a) (1. -. fr a) in
    let grid = min (g q.x) (min (g q.y) (g q.z)) in
    if grid < 0.08 then 0.95
    else clamp (0.15 +. 0.3 *. fbm (mul q 0.4) 2) 0. 1.
  else if kind = sh_lacquer then
    (* lacquer: very fine orange peel + soft streaks *)
    clamp (0.3 +. 0.4 *. fbm (had q (v3 0.3 3. 3.)) 3
           +. 0.2 *. fbm (mul q 6.) 2) 0. 1.
  else if kind = sh_wallpanel then
    (* fluted wall panel: vertical grooves *)
    let f = q.x -. floor q.x in
    let groove = smooth_step 0.0 0.18 (min f (1. -. f)) in
    clamp (0.9 -. 0.65 *. groove
           +. 0.15 *. fbm (had q (v3 4. 0.4 4.)) 2) 0. 1.
  else if kind = sh_boucle then
    (* boucle cushion: looped yarn cells *)
    let v = voronoi q in
    clamp (0.25 +. 0.6 *. smooth_step 0.05 0.45 v
           +. 0.3 *. fbm (mul q 3.) 2) 0. 1.
  else if kind = sh_tvimage then
    (* procedural screen picture: warm interior blobs, horizon
       band, figure-like vertical mass; s mixes dark/amber *)
    let horizon = smooth_step 0.35 0.55 (q.z -. floor q.z) in
    let blobs = fbm (v3 (q.x *. 1.4) (q.y *. 1.4) (q.z *. 2.2)) 4 in
    let figure = smooth_step 0.55 0.75
                   (fbm (v3 (q.x *. 0.8 +. 3.) q.y (q.z *. 1.2)) 3) in
    clamp (0.15 +. 0.45 *. blobs +. 0.35 *. figure
           +. 0.2 *. horizon) 0. 1.
  else if kind = sh_fruit then
    (* fruit skin: blush mottling + lenticel speckle *)
    let sp = hash3 (int_of_float (floor (q.x *. 6.)))
                   (int_of_float (floor (q.y *. 6.)))
                   (int_of_float (floor (q.z *. 6.))) in
    clamp (0.2 +. 0.55 *. fbm (mul q 1.6) 4
           +. 0.3 *. smooth_step 0.78 0.96 sp) 0. 1.
  else if kind = sh_petal then
    (* petal: soft gradient + fine veins *)
    let vein = (1. -. abs_float (sin (q.x *. 22.
                  +. 3. *. fbm (mul q 2.) 2))) ** 3. in
    clamp (0.25 +. 0.4 *. fbm (mul q 1.2) 3 +. 0.35 *. vein) 0. 1.
  else if kind = sh_enamel then
    (* appliance enamel: fine peel, very low amplitude *)
    clamp (0.42 +. 0.18 *. fbm (mul q 3.) 3) 0. 1.
  else 0.

(* Optional per-material extras: side table so [material] record and
   blender_common literals stay unchanged. Index = material index. *)
(* Photo image (upstream mesh.rt Img): linear RGB, top row first;
   mip copies may follow in px (uv.rt shrink/sheet). *)
type img = { iw : int; ih : int; ipx : v3 array }
let images : img array ref = ref [||]
let set_images a = images := a

(* Coat of hair (upstream mesh.rt Fur). num = length, density, thick,
   lift, clump, curl, jitter, export (about how many strands go
   into files, 1.3.2). color/tip x<0: the part's own. *)
type fur = {
  num : float array; lie : v3; fcolor : v3; ftip : v3;
  mid : v3; first : int;
}
let default_fur = {
  num = [| 0.; 1.; 0.; 0.5; 0.5; 0.; 0.4; 0. |];
  lie = v3 0. 0. (-1.); fcolor = splat (-1.); ftip = splat (-1.);
  mid = zero; first = 0;
}
(* upstream comb(): fit open length/thick/density to part lo..hi *)
let comb_fur f lo hi first =
  let num = Array.copy f.num in
  let size = len (sub hi lo) in
  if num.(0) <= 0. then num.(0) <- size *. 0.05;
  num.(2) <- max (if num.(2) > 0. then num.(2) else num.(0) /. 120.)
               (2e-6 *. size *. size /. num.(0));
  num.(1) <- num.(1) *. 5. /. (num.(0) *. num.(2));
  { f with num; mid = mul (add lo hi) 0.5; first }

type material_extra = {
  shader : int; color2 : v3; shader_scale : float; bump : float;
  center : v3; half_height : float;
  sss : float; sss_color : v3; sss_radius : v3;
  (* upstream Material fields carried here: snow = alpine snow line /
     wood plank width / grime amount; lit = windows lit fraction /
     pattern-glow gate; fin/fin_k = finish kind (1 none 2 solid
     3 cloth) and lumps per unit; wear = fx.y; dirt = fx.z
     (trace occlusion darkening, upstream render.rt:2525);
     rest = the part was bent/turned, so material lookup goes
     through the rest triangle (upstream mt.rest > 0);
     grain_x/grain_up =
     Place axes; emissive/emission_strength for windows/lit;
     ti = photo map indices 1-based into set_images (colour, rough,
     height, clearcoat, normal), tscale tile metres, uv = sheet
     triple ((u,v,footprint), du, dv), uv.(0).z>0 selects sheet. *)
  snow : float; lit : float; fin : int; fin_k : float;
  wear : float; dirt : float; rest : bool;
  rough_var : float; round_fx : float;
  grain_x : v3; grain_up : v3;
  emissive : v3; emission_strength : float;
  ti : int array; tscale : float; uv : v3 array;
  fur : fur option;
  edge : v3; (* metal edge tint (upstream Material.edge);
                zero = Schlick / preset-signature shim *)
  aniso : float; brush : int;
  uv_axes : v3 * v3 * v3; (* part frame for soft triplanar UV *)
  (* upstream Material.aniso/brush: aniso>0 -> Mat.asp =
     sqrt(1-0.9*clamp aniso); brush 1 spun / 2 sunburst
     sets Mat.bt from the hit point around center *)
}

let default_extra = {
  shader = 0; color2 = splat 0.8; shader_scale = 1.; bump = 0.;
  center = zero; half_height = 1.;
  sss = 0.; sss_color = zero; sss_radius = splat 0.01;
  snow = 0.; lit = 0.; fin = 1; fin_k = 0.; wear = 0.; dirt = 0.;
  rest = false; rough_var = 0.;
  round_fx = 0.;
  grain_x = v3 1. 0. 0.; grain_up = v3 0. 0. 1.;
  emissive = zero; emission_strength = 1.;
  ti = [|0;0;0;0;0;0|]; tscale = 1.; uv = [|zero; zero; zero|];
  fur = None; edge = zero; aniso = 0.; brush = 0;
  uv_axes = (v3 1. 0. 0., v3 0. 1. 0., v3 0. 0. 1.);
}

let material_extras : material_extra array ref = ref [||]
let set_material_extras a = material_extras := a
(* upstream by_day: lamps behind windows hardly show by day;
   the world sun divides windows materials' emission_strength
   by max(1 - 8*sun.dir.z*sun.power*lum(sun.color), 1).
   Set by apply_world_sun at meter/render entry (the sun colour
   there is already physical-sky attenuated, upstream order);
   1 = no world sun. *)
let by_day_den = ref 1.
let eff_emission_strength ex =
  if ex.shader = sh_windows
  then ex.emission_strength /. !by_day_den
  else ex.emission_strength
let extra_of mi =
  if mi >= 0 && mi < Array.length !material_extras then !material_extras.(mi)
  else default_extra

(* Per-triangle photo UV corners, parallel to bvh.tris (upstream
   uv_records in edges; tscale<0 on the material selects them).
   Corner z>0 marks a usable UV; trace() builds the sheet triple
   (upstream Ctx::uv) per hit. Empty = triplanar photo lookup. *)
let tri_uvs : (v3 * v3 * v3) array ref = ref [||]
let set_tri_uvs a = tri_uvs := a

(* Per-triangle rounded-edge neighbour face normals (upstream
   Ctx::edges): 9 floats per tri, opposite corner k at k*3, zero
   = no hard neighbour. Parallel to bvh.tris. *)
let tri_edges : float array ref = ref [||]
let set_tri_edges a = tri_edges := a

(* Per-triangle rest corners (upstream rest_records in edges):
   the triangle as it was before bind() bent the part and, for a
   look that turns with it, before rot() turned it, projected
   into the turned axes (at_rest). Parallel to bvh.tris; a zero
   triple / short array = no rest record. Only materials with
   extra.rest consult it (upstream mt.rest > 0). *)
let tri_rest : (v3 * v3 * v3) array ref = ref [||]
let set_tri_rest a = tri_rest := a
let rest_tri_of ti =
  if ti >= 0 && ti < Array.length !tri_rest then
    let (a, b, c) = !tri_rest.(ti) in
    if a = zero && b = zero && c = zero then None
    else Some (a, b, c)
  else None

(* upstream intersect_scene rounded-edge blend + silhouette tilt:
   within round_fx of a hard edge the shading normal turns toward
   the neighbouring face normal, mean on the edge itself. *)
let round_normal tri prim hu hv n d =
  let r = (extra_of tri.mat).round_fx in
  let n =
    if r <= 0. || Array.length !tri_edges < (prim + 1) * 9 then n
    else begin
      let a2 = len (cross tri.e1 tri.e2) in
      let bs = [| 1. -. hu -. hv; hu; hv |] in
      let ls = [| len (sub tri.e2 tri.e1); len tri.e2; len tri.e1 |] in
      let nn = ref n in
      for k = 0 to 2 do
        let b = prim * 9 + k * 3 in
        let nb = v3 !tri_edges.(b) !tri_edges.(b+1) !tri_edges.(b+2) in
        let dd = bs.(k) *. a2 /. max ls.(k) 1e-30 in
        if dd < r && len2 nb > 0. then begin
          let ss = 0.5 -. 0.5 *. dd /. r in
          nn := add (mul !nn (1. -. ss)) (mul nb ss)
        end
      done;
      norm !nn
    end in
  ignore d; n

(* pixel angle for footprints / SSS gate (upstream Ctx.pix);
   render() sets it, callers may too *)
let pix_angle = ref 0.
let set_pix_angle x = pix_angle := x

let fract x = x -. floor x
let again x = fract (x *. 61.)
let chance x y z =
  hash3 (int_of_float x) (int_of_float y) (int_of_float z)
let noise_v p = fst (value_noise p)
let turn_q q =
  v3 (0.8 *. q.y +. 0.6 *. q.z)
     (0.36 *. q.y -. 0.8 *. q.x -. 0.48 *. q.z)
     (0.64 *. q.z -. 0.6 *. q.x -. 0.48 *. q.y)
let unturn g =
  v3 (-0.8 *. g.y -. 0.6 *. g.z)
     (0.8 *. g.x +. 0.36 *. g.y -. 0.48 *. g.z)
     (0.6 *. g.x -. 0.48 *. g.y +. 0.64 *. g.z)
let grain_axes x up =
  let y = norm (cross up x) in (x, y, cross x y)

(* upstream planks(): floor boards w wide along x, 7x as long *)
let planks p w fp =
  let glued = w < 0. in
  let w = abs_float w in
  let len_ = w *. (if glued then 1e4 else 7.) in
  let j = floor (p.y /. w) in
  let u = p.x /. len_ +. hash3 (int_of_float j) 3 11 in
  let h = hash3 (int_of_float (floor u)) (int_of_float j) 5 in
  let fy = (p.y /. w -. j) *. w and fx = (u -. floor u) *. len_ in
  let e = min (min fy (w -. fy)) (min fx (len_ -. fx)) in
  let h7 = h *. 7. in
  let gap = 1. -. smooth_step 0.0008 (0.0008 +. fp +. 1e-4) e in
  let p = add p (v3 (h *. 40.) ((h7 -. floor h7) *. 4.) h) in
  if glued then (p, 0.88 +. 0.24 *. h, gap *. 0.25)
  else (p, 0.8 +. 0.35 *. h, gap)

(* upstream brick(): tone + lean, far blends to one tone *)
let brick_tone m ex q s v far =
  let row = floor q.z in
  let at x = floor ((x +. row) *. 0.5) in
  let a = chance (at q.x) (at q.y) row in
  let b = again a in
  let k = if s >= 1. then 0.5 +. v
          else if b > 0.95 then 0.7 else 0.86 +. 0.24 *. a in
  let s = min (s +. 0.12 *. b) 1. in
  let near = 1. -. far in
  (mul (lerpv m.base ex.color2 (s *. near +. 0.2 *. far))
     (k *. near +. far),
   mul (v3 (a -. 0.5) (b -. 0.5) (a -. b)) (near *. 0.05))

(* upstream grime(): light left on a wall *)
let grime p up down n k =
  let v = noise_v (mul p 0.4) -. 0.5 in
  let t = ref (-.v *. 0.6) in
  if abs_float n.z < 0.5 then begin
    let s = smooth_step 0.45 0.9
              (noise_v (v3 (p.x *. 3.) (p.y *. 3.) (p.z *. 0.15))) in
    t := !t +. 0.55 *. s *. (0.25 +. 1. /. (1. +. down *. down))
         +. 0.4 *. smooth_step 1.5 0. (up +. 2. *. v)
  end;
  1. -. k *. !t

(* upstream windows() + open() + inside() *)
let win_open o fl half =
  let up = o.y -. fl in
  abs_float (o.x *. 2. -. half -. 0.5) < 0.47 && up < 1.
  && up > (if fl > 0. then 0.3 else 0.05)

let win_inside o e wide bay r =
  let up = e.y > 0. in
  let tu = ((if e.x > 0. then wide else 0.) -. o.x) /. e.x in
  let tv = ((if up then 0.96 else 0.1) -. o.y) /. e.y in
  let t = ref (min (min tu tv) (1. +. 1.5 *. r)) in
  let shade = ref (0.45 +. 0.35 *. r) in
  if !t = tv then begin
    shade := if up then 0.75 else 0.2;
    if up && max (abs_float (fract ((o.x +. e.x *. !t) *. bay *. 2.)
                             -. 0.5) *. 3.)
                 (abs_float (fract (!t *. 1.6) -. 0.5)) < 0.36
    then shade := 5.
  end;
  let deep = 0.25 +. 0.4 *. again r in
  let k = again (floor ((o.x +. e.x *. deep) *. bay *. 5.) *. 0.0137 +. r) in
  if !t > deep && o.y +. e.y *. deep < 0.13 +. 0.25 *. k *. k then begin
    t := deep; shade := 0.1 +. 0.4 *. again k
  end;
  (min !shade 1. *. 0.4 /. (1. +. 4. *. !t *. !t),
   !shade *. (0.4 +. 0.8 *. max (o.y +. e.y *. !t) 0.))

let windows m ex p n d fp wall =
  let side = abs_float n.x > abs_float n.y in
  let (x, ex_, nx) = if side then (p.y, d.y, n.x)
                     else (p.x, d.x, n.y *. 2.) in
  let bay = if ex.bump > 0. then ex.bump else 1. in
  let deep = max (-.dot d n) 0.05 in
  let o = ref (v3 (x /. bay *. ex.shader_scale)
                  ((p.z +. ex.half_height) *. ex.shader_scale) 0.) in
  let e = v3 (ex_ /. bay /. deep +. 1e-9) (d.z /. deep +. 1e-9) 1. in
  let fl = floor !o.y in
  let half = floor (!o.x *. 2.) in
  let hole = win_open !o fl half in
  o := add !o (mul e 0.03);
  let gl = ref (if hole && win_open !o fl half then 1. else 0.) in
  let f = float_of_int (int_of_float
            (ex.center.x *. 7.3 +. ex.center.y *. 3.1
             +. (if nx > 0. then 1. else if nx < 0. then -1. else 0.)
                *. 5.)) in
  let lit = if ex.lit > 0. then ex.lit else 0.5 in
  let all = chance fl f 7. in
  let wide = floor (1. +. 5. *. all) in
  let g = floor (!o.x /. wide) in
  let on = chance g fl f in
  let r = again on in
  let bright = if on < lit || again all < lit *. 0.3
               then 0.2 +. 0.8 *. r *. r else 0. in
  let h = chance half fl f in
  let xh = (h -. 0.5) *. 0.016 +. (!o.x *. 2. -. half -. 0.5) *. 0.006 in
  o := { !o with x = !o.x -. g *. wide; y = !o.y -. fl };
  let (c, light) =
    if fl > 0. && 1. -. !o.y < 0.68 *. r +. 0.45 *. h -. 0.54
    then (0.45, 0.35) else win_inside !o e wide bay r in
  let a = smooth_step 0.05 0.7 fp in
  gl := !gl *. (1. -. a);
  let light = bright *. (light *. !gl +. 0.37 *. a) in
  let c = c *. !gl +. 0.05 *. a in
  let gl = !gl +. 0.64 *. a in
  let t = 0.4 *. again (f *. 0.017) +. 0.5 *. again r in
  let tint = mul (v3 (1. -. 0.18 *. t) (0.72 +. 0.2 *. t)
                     (0.45 +. 0.55 *. t))
               (light *. eff_emission_strength ex) in
  let wall = mul wall ((1. -. gl) *. (if hole then 0.5 else 1.)) in
  (add wall (mul ex.color2 (c *. 5.)), had ex.emissive tint,
   mul (v3 xh xh ((again h -. 0.5) *. 0.016)) gl, gl)

(* upstream uv.rt sheet()/around()/pixel() + render bil/texel/tri/photo *)
let img_smaller (at, w, h) =
  (at + w * h, max (w / 2) 1, max (h / 2) 1)
(* Build the mip chain img_sheet walks: levels stored
   contiguously after the base image, box-averaged in
   linear space, odd edges partitioned so no row/column
   is dropped.  Without this, sheet sampling read past
   the base image and clamped to its last pixels
   (grey/black texture).  Adopted from expert branch
   dot-clay-sculpt-fixes (reference only). *)
let with_mips im =
  let rec total ((at, w, h) as level) =
    if w = 1 && h = 1 then at + 1 else total (img_smaller level) in
  if im.iw < 1 || im.ih < 1
     || Array.length im.ipx <> im.iw * im.ih
     || im.iw * im.ih = 1 then im
  else begin
    let px = Array.make (total (0, im.iw, im.ih)) zero in
    Array.blit im.ipx 0 px 0 (Array.length im.ipx);
    let rec build ((at, w, h) as level) =
      if w > 1 || h > 1 then begin
        let ((dest, nw, nh) as next) = img_smaller level in
        for y = 0 to nh - 1 do
          let y0 = y * h / nh and y1 = (y + 1) * h / nh in
          for x = 0 to nw - 1 do
            let x0 = x * w / nw and x1 = (x + 1) * w / nw in
            let acc = ref zero in
            for j = y0 to y1 - 1 do
              for i = x0 to x1 - 1 do
                acc := add !acc px.(at + j * w + i)
              done
            done;
            px.(dest + y * nw + x) <-
              mul !acc (1. /. float_of_int ((x1 - x0) * (y1 - y0)))
          done
        done;
        build next
      end in
    build (0, im.iw, im.ih);
    { im with ipx = px }
  end
let img_pixel im (at, w, h) x y =
  let i = at + (int_of_float y mod h) * w + (int_of_float x mod w) in
  im.ipx.(min i (Array.length im.ipx - 1))
let img_around im ((_, w, h) as at) u v =
  let (w, h) = (float_of_int w, float_of_int h) in
  let x = (u -. floor u) *. w +. w -. 0.5 in
  let y = (floor v +. 1. -. v) *. h +. h -. 0.5 in
  let s = x -. floor x in
  lerpv (lerpv (img_pixel im at x y) (img_pixel im at (x+.1.) y) s)
        (lerpv (img_pixel im at x (y+.1.))
               (img_pixel im at (x+.1.) (y+.1.)) s)
        (y -. floor y)
let img_sheet im uv off =
  let (w, h) = (float_of_int im.iw, float_of_int im.ih) in
  let u = uv.(0).x +. dot off uv.(1) /. w in
  let v = uv.(0).y +. dot off uv.(2) /. h in
  let n = ref (uv.(0).z *. max w h) in
  let rec sample ((_, w, h) as level) =
    let ((offset, nw, nh) as next) = img_smaller level in
    if !n <= 1. || (w = 1 && h = 1)
       || offset + nw * nh > Array.length im.ipx
    then img_around im level u v
    else if !n >= 2. then (n := !n *. 0.5; sample next)
    else lerpv (img_around im level u v)
               (img_around im next u v) (!n -. 1.) in
  sample (0, im.iw, im.ih)
let bil px w h x y =
  let fx = clamp (x -. 0.5) 0. (float_of_int w -. 1.001) in
  let fy = clamp (y -. 0.5) 0. (float_of_int h -. 1.001) in
  let x0 = int_of_float fx and y0 = int_of_float fy in
  let tx = fx -. floor fx and ty = fy -. floor fy in
  let row yy =
    let i = min yy (h - 1) * w in
    let at xx = px.(i + min xx (w - 1)) in
    add (mul (at x0) (1. -. tx)) (mul (at (x0+1)) tx) in
  add (mul (row y0) (1. -. ty)) (mul (row (y0+1)) ty)
let texel im u v =
  let (w, h) = (float_of_int im.iw, float_of_int im.ih) in
  let v = v *. w /. h in
  bil im.ipx im.iw im.ih ((u -. floor u) *. w) ((floor v +. 1. -. v) *. h)
let tri_photo im p off n s uv =
  if Array.length uv >= 3 && uv.(0).z > 0. then img_sheet im uv off
  else
    let p = mul (add p (mul off (s /. float_of_int im.iw))) (1. /. s) in
    let a = had (had n n) (had n n) in
    let axis v k = if k = 0 then v.x else if k = 1 then v.y else v.z in
    let c = ref zero in
    for k = 0 to 2 do
      if axis a k > 1e-3 then
        c := add !c (mul (texel im (axis p (if k = 0 then 1 else 0))
                                (axis p (if k = 2 then 1 else 2)))
                       (axis a k))
    done;
    mul !c (1. /. (a.x +. a.y +. a.z))

(* upstream photo(): returns base, rough, normal, clearcoat, emit;
   slot 5 (SSS weight map) additionally returns sss_w *)
let photo m ex pw n base rough emit =
  let get k off =
    let i = ex.ti.(k) in
    if i > 0 && i <= Array.length !images then
      Some (tri_photo !images.(i-1) pw off n
              (if ex.tscale < 0. then 1. else ex.tscale) ex.uv)
    else None in
  let base = ref base and rough = ref rough and nn = ref n in
  let coat = ref m.clearcoat and emit = ref emit in
  (match get 0 zero with
   | Some c -> base := had c m.base; emit := had !emit c | None -> ());
  (match get 1 zero with Some c -> rough := lum c | None -> ());
  (match get 3 zero with Some c -> coat := lum c | None -> ());
  let sss_w = match get 5 zero with
    | Some c -> lum c | None -> 1. in
  let k = if ex.ti.(4) > 0 then 4 else 2 in
  (match get k zero with
   | Some c ->
     let (t1, t2) = if Array.length ex.uv >= 3 && ex.uv.(0).z > 0.
                    then (ex.uv.(1), ex.uv.(2)) else onb n in
     let g =
       if k = 4 then
         let s = (if ex.bump > 0. then ex.bump else 1.)
                 /. max (c.z -. 0.5) 1e-3 in
         v3 ((0.5 -. c.x) *. s) ((0.5 -. c.y) *. s) 1.
       else
         let lum_at off = match get k off with
           | Some cc -> lum cc | None -> lum c in
         v3 (lum_at t1 -. lum c) (lum_at t2 -. lum c) ex.bump in
     nn := norm (sub n (mul (add (mul t1 g.x) (mul t2 g.y)) g.z))
   | None -> ());
  (!base, !rough, !nn, !coat, !emit, sss_w)

(* upstream finish(): solid lumps / cloth threads *)
let finish ex p fp base rough n =
  let q = mul (turn_q p) ex.fin_k in
  let (v, g) = fbm_d q 3 in
  let v = v -. 0.5 in
  if ex.fin = 2 then
    (mul base (1. +. 0.4 *. v),
     rough +. (0.2 +. rough) *. max v (-0.1),
     norm (sub n (mul (unturn g) 0.02)))
  else
    let tone = ref (1. +. 0.5 *. v) in
    let k = ex.fin_k *. 40. in
    let near = clamp (1.5 -. fp *. k *. 6.) 0. 1. in
    let s = ref ex.grain_x and t = ref (cross ex.grain_up ex.grain_x) in
    let up = cross !s !t in
    if abs_float (dot n !s) > 0.7 then s := up
    else if abs_float (dot n !t) > 0.7 then t := up;
    let x = dot p !s *. k and y = dot p !t *. k in
    let i = floor x and j = floor y in
    let c = ref (x -. i -. 0.5) and d = ref (y -. j -. 0.5) in
    let id = ref i in
    if (i +. j) *. 0.5 <> floor ((i +. j) *. 0.5) then begin
      let tmp = !c in c := !d; d := tmp; id := j +. 0.5;
      let tmp = !s in s := !t; t := tmp
    end;
    let cc = 1. -. 4. *. !c *. !c and dd = 1. -. 1.6 *. !d *. !d in
    let g = sub (mul (unturn g) 0.02)
              (mul (add (mul !s (4. *. !c *. dd))
                        (mul !t (1.6 *. !d *. cc))) near) in
    tone := !tone +. near *. (0.5 *. cc *. dd -. 0.3
              +. 0.3 *. (hash3 (int_of_float (!id *. 2.)) 1 23 -. 0.5));
    (mul base !tone, rough,
     norm (sub n (sub g (mul n (dot g n)))))

(* upstream wear(): smudges + fine ripple *)
let wear w q fp base rough n =
  let sm = fbm (add (mul q 25.) (v3 3.1 7.7 1.3)) 4 in
  let g = unturn (snd (fbm_d (mul (turn_q q) 250.) 3)) in
  let gt = sub g (mul n (dot g n)) in
  (mul base (1. -. 0.12 *. w *. sm),
   rough +. w *. 0.25 *. smooth_step 0.4 0.8 sm,
   norm (sub n (mul gt (w *. 0.02
                         *. clamp (1. -. fp *. 500.) 0. 1.))))

(* ---- soft-material triplanar UV: mirror of fast_kernel
   proc_s2/proc_tri. 2D weave/grain per projection plane,
   |n|^4 blend in the part frame (ex.uv_axes): true mm scale,
   direction follows the part, no stretch/flip on cushions. ---- *)
let soft_kind k =
  k = sh_fabric || k = sh_leather || k = sh_carpet
  || k = sh_rattan || k = sh_linen || k = sh_sheer
  || k = sh_boucle
let hash2 x y = hash3 x y 17
let noise2 x y =
  let xi = floor x and yi = floor y in
  let tx = x -. xi and ty = y -. yi in
  let fx = tx *. tx *. (3. -. 2. *. tx)
  and fy = ty *. ty *. (3. -. 2. *. ty) in
  let ix = int_of_float xi and iy = int_of_float yi in
  let a = hash2 ix iy and b = hash2 (ix+1) iy
  and c = hash2 ix (iy+1) and d = hash2 (ix+1) (iy+1) in
  a +. fx *. (b -. a) +. fy *. (c -. a)
  +. fx *. fy *. (a -. b -. c +. d)
let fbm2 x y oct =
  let s = ref 0. and a = ref 0.5 and qx = ref x and qy = ref y in
  for _ = 1 to oct do
    s := !s +. !a *. noise2 !qx !qy;
    qx := !qx *. 2.03 +. 1.7; qy := !qy *. 2.03 +. 9.2;
    a := !a *. 0.5
  done; !s *. 2.
let vor2 x y =
  let xi = int_of_float (floor x) and yi = int_of_float (floor y) in
  let b1 = ref 1e9 and b2 = ref 1e9 and bc = ref 0. in
  for i = -1 to 1 do for j = -1 to 1 do
    let cx = xi + i and cy = yi + j in
    let px = float cx +. hash2 cx cy
    and py = float cy +. hash2 cy (cx + 7) in
    let dx = px -. x and dy = py -. y in
    let d = dx *. dx +. dy *. dy in
    if d < !b1 then (b2 := !b1; b1 := d; bc := hash2 (cx+31) (cy+7))
    else if d < !b2 then b2 := d
  done done;
  (sqrt !b1, sqrt !b2 -. sqrt !b1, !bc)
let weave_s u v slub =
  let uu = u +. slub *. (fbm2 (u *. 0.35) (v *. 0.10) 2 -. 0.5)
  and vv = v +. slub *. (fbm2 (u *. 0.10) (v *. 0.35) 2 -. 0.5) in
  let iu = int_of_float (floor uu) and iv = int_of_float (floor vv) in
  let fu = uu -. floor uu and fv = vv -. floor vv in
  let warp = sin (pi *. fu) and weft = sin (pi *. fv) in
  let crown = if (iu + iv) mod 2 <> 0 then warp *. warp
              else weft *. weft in
  clamp (0.30 +. 0.38 *. crown +. 0.14 *. min warp weft
         +. 0.16 *. (fbm2 (u *. 0.22) (v *. 0.22) 2 -. 0.5)) 0. 1.
let pattern2 kind u v =
  if kind = sh_fabric then weave_s u v 0.12
  else if kind = sh_linen then
    let band = 0.5 +. 0.5 *. sin (2. *. pi *. (v *. 0.13)
                                  +. 4. *. fbm2 (u*.0.2) (v*.0.2) 2) in
    clamp (weave_s u v 0.55 +. 0.10 *. (band -. 0.5)) 0. 1.
  else if kind = sh_boucle then
    let (_, edge, cell) = vor2 u v in
    clamp (0.28 +. 0.42 *. smooth_step 0.04 0.34 edge
           +. 0.20 *. (cell -. 0.5)
           +. 0.14 *. (fbm2 (u*.2.2) (v*.2.2) 2 -. 0.5)) 0. 1.
  else if kind = sh_leather then
    let (_, edge, cell) = vor2 u v in
    let crease = 1. -. smooth_step 0. 0.14 edge in
    let pore = smooth_step 0.78 0.95 (noise2 (u*.3.1) (v*.3.1)) in
    clamp (0.52 -. 0.34 *. crease +. 0.16 *. (cell -. 0.5)
           +. 0.10 *. (fbm2 (u*.0.8) (v*.0.8) 2 -. 0.5)
           +. 0.10 *. pore) 0. 1.
  else if kind = sh_carpet then
    let sp = hash2 (int_of_float (floor (u*.2.)))
                   (int_of_float (floor (v*.2.))) in
    clamp (0.34 +. 0.34 *. fbm2 (u*.0.7) (v*.0.7) 3
           +. 0.26 *. (sp -. 0.5)) 0. 1.
  else if kind = sh_sheer then
    let stripe = 0.5 +. 0.5 *. sin (2. *. pi *. u) in
    clamp (0.30 +. 0.34 *. stripe *. stripe
           +. 0.16 *. (weave_s (u*.2.) (v*.2.) 0.1 -. 0.5)) 0. 1.
  else if kind = sh_rattan then
    let w = weave_s u v 0.05 in
    clamp (0.88 -. 0.62 *. smooth_step 0.30 0.48 w
           +. 0.12 *. (fbm2 (u*.1.5) (v*.1.5) 2 -. 0.5)) 0. 1.
  else 0.5
let pattern_tri kind lp ln scale =
  let qx = lp.x *. scale and qy = lp.y *. scale
  and qz = lp.z *. scale in
  let pw a = let a = abs_float a in a *. a *. a *. a in
  let wx = pw ln.x and wy = pw ln.y and wz = pw ln.z in
  let ws = wx +. wy +. wz in
  if ws < 1e-9 then pattern2 kind qx qy
  else (wx *. pattern2 kind qy qz +. wy *. pattern2 kind qx qz
        +. wz *. pattern2 kind qx qy) /. ws

(* upstream eval_material, whole: pattern/planks/brick/grime/windows/
   alpine/lit/bump, then finish/wear/rough_var/photo. fp = pixel
   footprint in metres. Residual: windows gloss f0 term has no field
   in [material]; rough/metallic gloss applied, f0 not. *)
let pattern_fast_cache : (material * material_extra * material) option ref =
  ref None
(* upstream eval_material Mat.asp/bt verbatim: asp from
   aniso, bt spun/sunburst around the part centre (tex.0 =
   ex.center) in the pw frame *)
let asp_bt_of ex pw =
  let asp = if ex.aniso <= 0. then 1.
            else sqrt (1. -. 0.9 *. clamp ex.aniso 0. 1.) in
  let r = v3 (pw.x -. ex.center.x) (pw.y -. ex.center.y) 0. in
  let bt = if ex.brush = 1 then r
           else if ex.brush = 2 then cross (v3 0. 0. 1.) r
           else zero in
  (asp, bt)

(* blue-and-white porcelain wrap pattern, mirror of fast_kernel
   bw_pattern: u turns, v 0..1 part height, flowers repeats
   (negative = lid). Returns blue mask. *)
let bw_pattern u v flowers =
  let (v, flowers) = (v, flowers) in
  let lid = flowers < 0. in
  let cup = flowers > 50. in
  let nf = let f = abs_float flowers in
    let f = if cup then f -. 100. else f in max 1. f in
  let fu = u *. nf in
  let cell = fu -. floor fu in
  let line d w = clamp (1. -. abs_float d /. w) 0. 1. in
  let petal s x y bx by ang l w wash =
    let a = ang *. 0.0174533 in
    let sa = sin a and ca = cos a in
    let dx = x -. bx and dy = y -. by in
    let along = dx *. sa +. dy *. ca in
    let across = dx *. ca -. dy *. sa in
    let t = along /. l in
    if t < -0.04 || t > 1.04 then s
    else begin
      let tc = clamp t 0. 1. in
      let hw = w *. (sin (Float.pi *. (tc ** 0.78)) ** 0.72) in
      let margin = hw -. abs_float across in
      if margin < -0.017 then s
      else if margin < 0. then 0.03
      else begin
        let rel = if hw > 1e-6 then abs_float across /. hw else 0. in
        let val_ = ref (wash +. 0.30 *. tc -. 0.16 *. rel) in
        if abs_float (abs_float across -. hw *. 0.48) < 0.0045
        then val_ := 0.16;
        if abs_float across < 0.0045 then val_ := 0.96;
        if margin < 0.011 then val_ := 0.97;
        clamp !val_ 0. 1.
      end
    end in
  let lotus s x y sc =
    let x = x /. sc and y = (y +. 0.20) /. sc -. 0.20 in
    let s = List.fold_left (fun s (a, l) ->
      petal s x y 0. (-0.20) a l 0.088 0.80) s
      [(-78.,0.34);(-52.,0.40);(-27.,0.45);(0.,0.47);
       (27.,0.45);(52.,0.40);(78.,0.34)] in
    let s = List.fold_left (fun s a ->
      petal s x y 0. (-0.18) a 0.36 0.082 0.85) s
      [-62.;-38.;-14.;14.;38.;62.] in
    let s = List.fold_left (fun s a ->
      petal s x y 0. (-0.16) a 0.28 0.076 0.88) s
      [-42.;-20.;0.;20.;42.] in
    let s = petal s x y 0. (-0.18) (-108.) 0.24 0.062 0.85 in
    let s = petal s x y 0. (-0.18) 108. 0.24 0.062 0.85 in
    let s = petal s x y 0. (-0.20) (-135.) 0.19 0.052 0.82 in
    let s = petal s x y 0. (-0.20) 135. 0.19 0.052 0.82 in
    let s = petal s x y 0. (-0.15) 0. 0.24 0.062 0.78 in
    let s = petal s x y 0. (-0.13) 0. 0.16 0.040 0.45 in
    if sqrt (x*.x +. (y+.0.02)*.(y+.0.02)) < 0.020 then 0.95
    else s in
  let curl s x y cx cy flip =
    let dx = x -. cx and dy = y -. cy in
    let r = sqrt (dx*.dx +. dy*.dy) in
    let th = let t = atan2 dy (dx *. flip) in
      if t < 0. then t +. 6.28318 else t in
    let s = if th < 4.9 then
      max s (clamp ((0.010 -. abs_float (r -. (0.018 +. 0.0135*.th)))
                    /. 0.005) 0. 1. *. 0.93) else s in
    if r < 0.014 then max s 0.93 else s in
  let leaf s x y bx by ang l =
    petal s x y bx by ang l (l *. 0.30) 0.90 in
  let stem s y curve =
    max s (clamp ((0.021 -. abs_float (y -. curve)) /. 0.006)
             0. 1. *. 0.94) in
  if lid then begin
    let s = max (line (v -. 0.07) 0.010) (line (v -. 0.13) 0.007) in
    let x = (cell -. 0.5) *. 1.35 and y = (v -. 0.54) *. 1.55 in
    let s = stem s y (0.16 *. sin (fu*.6.28318+.0.8) -. 0.18) in
    let s = leaf s x y (-0.42) 0.02 (-65.) 0.20 in
    let s = leaf s x y 0.42 0.02 65. 0.20 in
    let s = curl s x y (-0.50) (-0.22) 1. in
    let s = curl s x y 0.50 (-0.22) (-1.) in
    let s = if v > 0.16 then lotus s x (y -. 0.12) 0.85 else s in
    clamp s 0. 1.
  end else if cup then begin
    let s = max (line (v-.0.10) 0.008)
      (max (line (v-.0.90) 0.008) (line (v-.0.95) 0.006)) in
    let x = (cell-.0.5)*.1.30 and y = (v-.0.50)*.1.65 in
    let c = 0.24 *. sin (fu*.6.28318+.1.0) in
    let s = stem s y c in
    let s = stem s y (-.c) in
    let s = leaf s x y (-0.40) 0.24 (-70.) 0.22 in
    let s = leaf s x y 0.40 (-0.24) 110. 0.22 in
    let s = curl s x y (-0.48) (-0.30) 1. in
    let s = curl s x y 0.48 0.30 (-1.) in
    clamp (lotus s x (y-.0.20) 0.90) 0. 1.
  end else begin
    let s = ref 0. in
    let up x = if x > !s then s := x in
    if v > 0.055 && v < 0.185 then begin
      let pu = u *. nf *. 3. in
      let pc = pu -. floor pu in
      let arch = sin (pc *. Float.pi) in
      let top = 0.100 +. 0.070 *. arch in
      if v < top && pc > 0.06 && pc < 0.94 then s := 0.93;
      up (line (v -. top) 0.005);
      if v > 0.070 && v < top -. 0.016 && pc > 0.14 && pc < 0.86
      then begin
        let itop = 0.090 +. 0.052 *. arch in
        if v > itop then s := min !s (line (v -. itop) 0.004);
        s := min !s (0.93 -. 0.85 *. line (pc -. 0.5) 0.07);
        let my = (v-.0.100)*.8. and mx = (pc-.0.5)*.1.2 in
        s := min !s (0.93 -. 0.80 *.
          line (sqrt (mx*.mx+.my*.my) -. 0.16) 0.05)
      end
    end;
    up (line (v -. 0.190) 0.0045);
    up (line (v -. 0.205) 0.0035);
    if v > 0.205 && v < 0.740 then begin
      let x = (cell-.0.5)*.1.45 and y = (v-.0.465)*.1.75 in
      let c1 = 0.24 *. sin (fu*.6.28318+.1.1) in
      s := stem !s y c1;
      s := stem !s y (-.c1);
      let c2 = 0.34 *. sin (fu*.6.28318+.2.6) in
      s := max !s (clamp ((0.013 -. abs_float (y-.c2))/.0.005)
                      0. 1. *. 0.90);
      s := max !s (clamp ((0.013 -. abs_float (y+.c2))/.0.005)
                      0. 1. *. 0.90);
      s := leaf !s x y (-0.46) 0.26 (-72.) 0.20;
      s := leaf !s x y 0.46 (-0.26) 108. 0.20;
      s := leaf !s x y (-0.52) (-0.34) (-115.) 0.16;
      s := leaf !s x y 0.52 0.34 65. 0.16;
      s := curl !s x y (-0.58) 0.38 1.;
      s := curl !s x y 0.58 (-0.38) (-1.);
      s := curl !s x y 0.60 0.16 (-1.);
      s := curl !s x y (-0.60) (-0.16) 1.;
      let bx = if cell < 0.5 then -0.725 else 0.725 in
      s := lotus !s (x-.bx) (y+.0.36) 0.36;
      s := lotus !s x (y-.0.06) 1.18
    end;
    if v > 0.730 && v < 0.870 then begin
      let pu = u *. nf *. 3. in
      let pc = pu -. floor pu in
      let x = (pc-.0.5)*.1.5 and y = (v-.0.802)*.7.2 in
      let yb = -0.24 -. 0.22 *. sin (pc *. Float.pi) in
      if y > yb then up 0.94;
      up (line (y-.yb) 0.035);
      if y > yb then begin
        let r = sqrt ((x/.1.55)*.(x/.1.55) +. (y-.0.14)*.(y-.0.14)) in
        if r < 0.27 then
          s := min !s (0.06 +. 0.90 *. line (r-.0.17) 0.040);
        let r2 = sqrt ((x-.0.44)*.(x-.0.44) +. y*.y) in
        if r2 < 0.17 then
          s := min !s (0.06 +. 0.90 *. line (r2-.0.10) 0.04);
        let r3 = sqrt ((x+.0.44)*.(x+.0.44) +. y*.y) in
        if r3 < 0.17 then
          s := min !s (0.06 +. 0.90 *. line (r3-.0.10) 0.04)
      end
    end;
    up (line (v -. 0.872) 0.004);
    if v > 0.880 && v < 0.968 then begin
      let pu = u *. 30. in
      let pc = pu -. floor pu in
      let pv = (v -. 0.880) /. 0.088 in
      let seg d cond = abs_float d +. (if cond then 1. else 0.) in
      let d = List.fold_left min 1e9
        [ seg (pv -. 0.85) (pc < 0.15 || pc > 0.9);
          seg (pc -. 0.9) (pv < 0.3 || pv > 0.85);
          seg (pv -. 0.3) (pc < 0.35 || pc > 0.9);
          seg (pc -. 0.35) (pv < 0.3 || pv > 0.62);
          seg (pv -. 0.62) (pc < 0.35 || pc > 0.68);
          seg (pc -. 0.15) (pv > 0.85) ] in
      up (line d 0.085 *. 0.96)
    end;
    up (line (v -. 0.972) 0.004);
    up (line (v -. 0.986) 0.005);
    clamp !s 0. 1.
  end

let eval_pattern_fp m ex pw n d fp =
  (* fast path: nothing in the extra can change the material;
     result identical to the full path below. The clamped material
     depends only on (m, ex), cached on physical identity. *)
  if ex.shader = 0 && ex.wear <= 0. && ex.rough_var <= 0.
     && (ex.fin <= 1 || fp *. ex.fin_k >= 0.3)
     && not (Array.exists (fun i -> i <> 0) ex.ti) then
    let (asp, bt) = asp_bt_of ex pw in
    (match !pattern_fast_cache with
     | Some (cm, cex, r) when cm == m && cex == ex -> (r, n, asp, bt)
     | _ ->
       let r = { m with rough = clamp m.rough 0.02 1.;
                 metallic = clamp m.metallic 0. 1.;
                 transmission = clamp m.transmission 0. 1.;
                 sheen = clamp m.sheen 0. 1.;
                 ior = max m.ior 1.0001;
                 emit = (if max_comp ex.emissive > 0.
                         then mul ex.emissive (eff_emission_strength ex)
                         else m.emit);
                 clearcoat = clamp m.clearcoat 0. 1. } in
       pattern_fast_cache := Some (m, ex, r);
       (r, n, asp, bt))
  else
  let base = ref m.base and rough = ref m.rough in
  let metallic = ref m.metallic in
  let emit = ref (mul ex.emissive (eff_emission_strength ex)) in
  if max_comp ex.emissive <= 0. then emit := m.emit;
  let nn = ref n and coat = ref m.clearcoat and sss_w = ref m.sss_w in
  if ex.shader <> 0 then begin
    let k = ex.shader in
    let far = ref 0. and lean = ref zero in
    let p = ref (sub pw ex.center) in
    let ax = if k = sh_wood || k = sh_marble
             then grain_axes ex.grain_x ex.grain_up
             else (v3 1. 0. 0., v3 0. 1. 0., v3 0. 0. 1.) in
    let (ax0, ax1, ax2) = ax in
    if k = sh_wood || k = sh_marble then
      p := v3 (dot !p ax0) (dot !p ax1) (dot !p ax2);
    let pt = ref 1. and gap = ref 0. in
    if ex.snow <> 0. && k = sh_wood then begin
      let (p', pt', gap') = planks !p ex.snow fp in
      p := p'; pt := pt'; gap := gap'
    end;
    let q = pattern_at !p ex.shader_scale n (k = sh_brick) in
    let iv = ref 0. in
    let (s, gn) =
      if k = sh_gradient then
        (clamp (0.5 +. 0.5 *. !p.z /. max ex.half_height 1e-9) 0. 1.,
         zero)
      else if k = sh_noise || k = sh_alpine then fbm_d q 5
      else if k = sh_ripple then
        if ex.bump > 0. then
          let f = norm (v3 d.x (d.y +. 1e-9) 0.) in
          let sd = v3 (-.f.y) f.x 0. in
          let (_, g) = fbm_d (v3 (dot q f) (dot q sd *. 0.25) q.z) 4 in
          (0., mul (add (mul f g.x) (mul sd (g.y *. 0.25)))
                 (abs_float n.z))
        else (0., zero)
      else if k = sh_brick then
        let (v, g) = fbm_d (mul q 3.) 3 in
        iv := 0.15 *. v;
        ((if mortar q then 1. else !iv), mul g 0.45)
      else if k = sh_bluewhite || k = sh_dragon then
        let u = atan2 !p.y !p.x /. (2. *. Float.pi) +. 0.5 in
        let v = clamp ((!p.z +. ex.half_height)
                       /. max (2. *. ex.half_height) 1e-9) 0. 1. in
        (bw_pattern u v ex.shader_scale, zero)
      else if soft_kind k then
        let (a0, a1, a2) = ex.uv_axes in
        let lp = v3 (dot !p a0) (dot !p a1) (dot !p a2)
        and ln = v3 (dot n a0) (dot n a1) (dot n a2) in
        (pattern_tri k lp ln ex.shader_scale, zero)
      else (pattern k !p ex.shader_scale
              (fp *. ex.shader_scale > 0.08), zero) in
    let base0 = lerpv m.base ex.color2 s in
    base := mul base0 (!pt *. (1. -. 0.8 *. !gap));
    rough := !rough +. (0.9 -. !rough) *. !gap;
    if k = sh_alpine then begin
      let line = if ex.snow <> 0. then ex.snow
                 else ex.center.z +. ex.half_height *. 0.35 in
      let rock = smooth_step 0.8 0.62 (n.z +. (s -. 0.5) *. 0.3) in
      let snow = smooth_step (-0.03) 0.03
                   ((pw.z -. line) /. max ex.half_height 1e-9
                    +. (s -. 0.5) *. 0.2)
                 *. smooth_step 0.45 0.65 (n.z +. (s -. 0.5) *. 0.2) in
      let grain = fbm (mul q 5.) 3 in
      base := lerpv (lerpv (mul m.base (0.7 +. 0.6 *. s))
                            (mul ex.color2 (0.6 +. 0.8 *. grain)) rock)
                    (v3 0.9 0.92 0.96) snow;
      rough := 0.9 -. 0.45 *. snow
    end;
    if ex.lit > 0. then emit := mul !emit s;
    let sm = ex.shader_scale
             /. (if k = sh_brick then 9.
                 else if k = sh_windows then 0.3 else 4.) in
    if k = sh_brick then begin
      far := smooth_step 0.3 1.5 (fp *. ex.shader_scale);
      let (b, l) = brick_tone m ex q s (!iv *. 3.) !far in
      base := b; lean := l
    end;
    (* upstream eval_material order: brick -> grime -> windows *)
    if ex.snow > 0. && (k = sh_brick || k = sh_windows || k = sh_noise)
    then
      base := mul !base (grime (mul pw sm)
                           ((!p.z +. ex.half_height) *. sm)
                           ((ex.half_height -. !p.z) *. sm) n ex.snow);
    if k = sh_windows && abs_float n.z < 0.5 then begin
      let (b, e, l, gloss) =
        windows m ex !p n d (fp *. ex.shader_scale) !base in
      base := b; emit := e; lean := l;
      metallic := !metallic *. (1. -. gloss);
      rough := !rough +. (0.03 -. !rough) *. gloss
    end;
    if !lean <> zero then nn := norm (add n !lean);
    if k = sh_marble || k = sh_wood then
      rough := clamp (!rough +. (s -. 0.5) *. 0.1) 0.02 1.;
    (* procedural roughness variation, same field as colour:
       grout/thread valleys rougher, glaze/metal streaks vary *)
    if k >= sh_fabric then begin
      let amp = if k = sh_tile || k = sh_slab then 0.55
                else if k = sh_brushed then 0.30
                else if k = sh_fabric || k = sh_carpet
                        || k = sh_linen || k = sh_boucle then 0.18
                else if k = sh_leather || k = sh_glaze
                        || k = sh_rattan || k = sh_blinds then 0.28
                else if k = sh_mirror || k = sh_screen then 0.04
                else if k = sh_fluted then 0.35
                else if k = sh_bluewhite || k = sh_dragon then 0.
                else if k >= sh_herringbone then 0.22
                else 0.12 in
      rough := clamp (!rough +. (s -. 0.5) *. amp) 0.02 1.;
    end;
    let bump_eff =
      if ex.bump > 0. then ex.bump
      else if k >= sh_fabric then 0.45 else 0. in
    if bump_eff > 0. && k <> sh_windows && k <> sh_bluewhite && k <> sh_dragon
       && (k <> sh_wood || fp *. ex.shader_scale < 0.2) then begin
      let e = 0.5 /. max ex.shader_scale 1e-3 *. 0.05 in
      let g =
        if k = sh_noise || k = sh_alpine || k = sh_ripple then
          mul gn ex.shader_scale
        else if k = sh_brick then
          let dd = e *. ex.shader_scale in
          let at axv =
            let qq = add q (mul axv dd) in
            ((if mortar qq then 1. else !iv +. dot gn axv *. dd)
             -. s) /. e in
          v3 (at (v3 1. 0. 0.)) (at (v3 0. 1. 0.)) (at (v3 0. 0. 1.))
        else if soft_kind k then
          let (a0, a1, a2) = ex.uv_axes in
          let lp = v3 (dot !p a0) (dot !p a1) (dot !p a2)
          and ln = v3 (dot n a0) (dot n a1) (dot n a2) in
          let at d = (pattern_tri k (add lp d) ln ex.shader_scale
                      -. s) /. e in
          (* gradient in part frame, rotated back to world *)
          add (add (mul a0 (at (v3 e 0. 0.)))
                   (mul a1 (at (v3 0. e 0.))))
              (mul a2 (at (v3 0. 0. e)))
        else
          v3 ((pattern k (add !p (v3 e 0. 0.)) ex.shader_scale false
               -. s) /. e)
             ((pattern k (add !p (v3 0. e 0.)) ex.shader_scale false
               -. s) /. e)
             ((pattern k (add !p (v3 0. 0. e)) ex.shader_scale false
               -. s) /. e) in
      let g = add (add (mul ax0 g.x) (mul ax1 g.y)) (mul ax2 g.z) in
      let gt = sub g (mul n (dot g n)) in
      nn := norm (sub !nn (mul gt ((1. -. !far) *. bump_eff
                                   *. (if soft_kind k then 0.0016
                                       else 0.02)
                                   /. max ex.shader_scale 1e-3
                                   *. ex.shader_scale)))
    end
  end;
  if ex.fin > 1 && fp *. ex.fin_k < 0.3 then begin
    let (b, r, nn') = finish ex (sub pw ex.center) fp !base !rough !nn in
    base := b; rough := r; nn := nn'
  end;
  if ex.wear > 0. then begin
    let (b, r, nn') = wear ex.wear (sub pw ex.center) fp !base !rough !nn in
    base := b; rough := r; nn := nn'
  end;
  if ex.rough_var > 0. then
    rough := !rough +. ex.rough_var *. 0.3
             *. smooth_step 0.3 0.85
                  (fbm (mul (turn_q (sub pw ex.center)) 30.) 5);
  if Array.exists (fun i -> i <> 0) ex.ti then begin
    let (b, r, nn', c, e, sw) = photo m ex pw !nn !base !rough !emit in
    base := b; rough := r; nn := nn'; coat := c; emit := e;
    sss_w := sw
  end;
  let (asp, bt) = asp_bt_of ex pw in
  ({ m with base = !base; rough = clamp !rough 0.02 1.;
            metallic = clamp !metallic 0. 1.; emit = !emit;
            transmission = clamp m.transmission 0. 1.;
            sheen = clamp m.sheen 0. 1.;
            ior = max m.ior 1.0001;
            clearcoat = clamp !coat 0. 1.; sss_w = clamp !sss_w 0. 1. }, !nn, asp, bt)

let eval_pattern m ex pw n d = eval_pattern_fp m ex pw n d 0.

(* ---- hair strand BSDF (upstream strand, Chiang et al. simplified) ---- *)
let frame_of e1 e2 =
  let x = norm e1 in
  let z = norm (cross e1 e2) in
  (x, cross z x, z)

let turned v (fx, fy, fz) (tx, ty, tz) =
  add (add (mul tx (dot v fx)) (mul ty (dot v fy))) (mul tz (dot v fz))

(* upstream Ctx::material: a part that bind() bent or rot()
   turned (for a look that turns with it) is looked up as it was
   before: the hit point goes to the rest triangle at the same
   barycentrics, n/d and the UV sheet directions turn with the
   triangle frame there and the shading normal turns back.
   Upstream also turns Mat.bt back with the shading normal.
   [t]/[ti] are
   the hit triangle and its index, [hu]/[hv] its barycentrics;
   [ex] already carries the sheet triple when tscale<0. *)
let material_at m ex t ti p n d fp hu hv =
  if not ex.rest then eval_pattern_fp m ex p n d fp
  else match rest_tri_of ti with
    | None -> eval_pattern_fp m ex p n d fp
    | Some (a, b, c) ->
      let e1 = sub b a and e2 = sub c a in
      let from = frame_of t.e1 t.e2 and to_ = frame_of e1 e2 in
      let ex =
        if Array.length ex.uv >= 3 && ex.uv.(0).z > 0. then
          { ex with uv = [| ex.uv.(0);
                            turned ex.uv.(1) from to_;
                            turned ex.uv.(2) from to_ |] }
        else ex in
      let pw = add (add a (mul e1 hu)) (mul e2 hv) in
      let (x, n', asp, bt) = eval_pattern_fp m ex pw
                      (turned n from to_) (turned d from to_) fp in
      (x, turned n' to_ from, asp, turned bt to_ from)

(* axis: strand direction; h: signed offset / radius in [-1,1];
   asp: through share (upstream m.asp). rng=None -> eval (value, wi);
   rng=Some -> sample (tint, wi). *)
let strand base rough axis h asp wo wi rng =
  let own = frame_of axis wo in
  let (ax, ay, _) = own in
  let so = dot wo ax and co = dot wo ay in
  let h = clamp h (-0.999) 0.999 in
  let go = asin h in
  let fr = fresnel_dielectric (co *. cos go) 1.55 in
  let go_in = 1. -. fr in
  let dull = 0.6 in
  let much = [| fr; go_in *. go_in *. (1. -. dull); go_in *. fr;
                go_in *. go_in *. dull |] in
  let tint = [| splat 1.; base; had base base; base |] in
  let of_ p =
    let k = float_of_int p in
    (so +. co *. (k *. 0.105 -. 0.07), rough *. 0.12 *. (k +. 1.),
     (1.2 *. go +. pi) *. k -. 2. *. go) in
  match rng with
  | Some rng ->
    let u = ref (rng_f rng) and p = ref 0 in
    while !p < 3 && !u > much.(!p mod 4) do
      u := !u -. much.(!p mod 4); incr p
    done;
    let u = rng_f rng in let v = rng_f rng in
    let (si, phi) =
      if !p > 2 then
        (sqrt u *. cos (2. *. pi *. rng_f rng),
         2. *. asin (2. *. v -. 1.) -. go)
      else
        let (s, w, turn) = of_ !p in
        let bell u w = w *. log (u /. (1. -. u) +. 1e-9) in
        (clamp (bell u w -. s) (-1.) 1., turn +. bell v 0.12) in
    let ci = sqrt (1. -. si *. si) in
    (tint.(!p mod 4),
     turned (v3 si (ci *. cos phi) (ci *. sin phi))
       (v3 1. 0. 0., v3 0. 1. 0., v3 0. 0. 1.) own)
  | None ->
    let tov = turned wi own (v3 1. 0. 0., v3 0. 1. 0., v3 0. 0. 1.) in
    let si = tov.x and phi = atan2 tov.z tov.y in
    let out = ref zero in
    for p = 0 to 3 do
      let k =
        if p > 2 then
          sqrt (max (1. -. si *. si) 0.) *. abs_float (cos ((phi +. go) *. 0.5))
          /. (pi *. 2.)
        else
          let (s, w, turn) = of_ p in
          let bell x w =
            let e = exp (-.abs_float x /. w) in
            e /. (w *. (1. +. e) *. (1. +. e)) in
          let x = (phi -. turn) /. (2. *. pi) in
          let k = bell (si +. s) w
                  *. bell ((x -. floor (x +. 0.5)) *. 2. *. pi) 0.12 in
          if p = 1 then k *. asp else k in
      out := add !out (mul tint.(p) (much.(p) *. k))
    done;
    (!out, wi)

(* Hair segments: caller-supplied via mk_hair_seg (hcolor = albedo)
   or grown by make_strands below (hdark: hcolor/hcolor2 are the
   upstream dark() values at both ends, bright() applied after the
   lerp at the hit, as upstream hair()). Ribbon facing the ray,
   upstream touch(). *)
type hair_seg = {
  hp0 : v3; haxis : v3; (* unit direction, length in hlen *)
  hlen : float; hradius : float; hradius2 : float;
  hcolor : v3; hcolor2 : v3; hdark : bool; hrough : float;
  hway0 : v3; hway1 : v3; (* strand way at both ends, upstream n0/n1 *)
  hmat : int; (* material index of the part it grew on, -1 unknown
                 (upstream Surf.mat for a strand: dirt fx.z and
                 roughness read it). Flat seg slot 23 carries it
                 in the record pack; the C grow must fill it too. *)
}
let mk_hair_seg hp0 haxis hlen hradius hcolor hrough =
  { hp0; haxis; hlen; hradius; hradius2 = hradius;
    hcolor; hcolor2 = hcolor; hdark = false; hrough;
    hway0 = haxis; hway1 = haxis; hmat = -1 }

let hair_segs : hair_seg array ref = ref [||]
(* Flat grown hair (32 doubles/seg, blob layout) from the C grow
   kernel; records materialise lazily for the OCaml path. *)
let hair_flat : float array ref = ref [||]
let hair_count () =
  if Array.length !hair_flat > 0 then Array.length !hair_flat / 32
  else Array.length !hair_segs
let materialize_hair () =
  if Array.length !hair_flat > 0 && Array.length !hair_segs = 0 then begin
    let f = !hair_flat and n = Array.length !hair_flat / 32 in
    hair_segs := Array.init n (fun i ->
      let b = i * 32 in
      { hp0 = v3 f.(b) f.(b+1) f.(b+2);
        haxis = v3 f.(b+3) f.(b+4) f.(b+5);
        hlen = f.(b+6); hradius = f.(b+7); hradius2 = f.(b+8);
        hcolor = v3 f.(b+9) f.(b+10) f.(b+11);
        hcolor2 = v3 f.(b+12) f.(b+13) f.(b+14);
        hdark = f.(b+15) <> 0.; hrough = f.(b+16);
        hway0 = v3 f.(b+17) f.(b+18) f.(b+19);
        hway1 = v3 f.(b+20) f.(b+21) f.(b+22);
        hmat = int_of_float f.(b+23) })
  end
type hair_node =
  | HLeaf of int * int
  | HNode of v3 * v3 * hair_node * hair_node
let hair_tree : hair_node option ref = ref None
let hair_order : int array ref = ref [||]
(* The OCaml tree is built lazily on first OCaml intersect: the
   C kernel builds its own wide BVH at registration, so scenes
   that stay on the C path never pay for this median-sort tree
   (it was the largest single grow cost on the fur bench). *)
let hair_tree_dirty = ref true
let set_hair segs =
  hair_segs := segs;
  hair_flat := [||];
  hair_tree := None;
  hair_order := [||];
  hair_tree_dirty := true
let build_hair_tree () =
  let segs = !hair_segs in
  let n = Array.length segs in
  let order = Array.init n (fun i -> i) in
  hair_order := order;
  (* flat bounds/centroids once, no v3 allocation in build/sort *)
  let bnd = Array.create_float (n * 6) in
  let cen = Array.create_float (n * 3) in
  for i = 0 to n - 1 do
    let sg = segs.(i) in
    let ex = sg.hp0.x +. sg.haxis.x *. sg.hlen in
    let ey = sg.hp0.y +. sg.haxis.y *. sg.hlen in
    let ez = sg.hp0.z +. sg.haxis.z *. sg.hlen in
    let r = max sg.hradius sg.hradius2 in
    let b = i * 6 in
    bnd.(b) <- min sg.hp0.x ex -. r;
    bnd.(b+1) <- min sg.hp0.y ey -. r;
    bnd.(b+2) <- min sg.hp0.z ez -. r;
    bnd.(b+3) <- max sg.hp0.x ex +. r;
    bnd.(b+4) <- max sg.hp0.y ey +. r;
    bnd.(b+5) <- max sg.hp0.z ez +. r;
    let c = i * 3 and half = sg.hlen *. 0.5 in
    cen.(c) <- sg.hp0.x +. sg.haxis.x *. half;
    cen.(c+1) <- sg.hp0.y +. sg.haxis.y *. half;
    cen.(c+2) <- sg.hp0.z +. sg.haxis.z *. half
  done;
  let rec build lo hi =
    if hi - lo <= 4 then HLeaf (lo, hi - lo)
    else begin
      let mnx = ref 1e30 and mny = ref 1e30 and mnz = ref 1e30 in
      let mxx = ref (-1e30) and mxy = ref (-1e30)
      and mxz = ref (-1e30) in
      let cmnx = ref 1e30 and cmny = ref 1e30 and cmnz = ref 1e30 in
      let cmxx = ref (-1e30) and cmxy = ref (-1e30)
      and cmxz = ref (-1e30) in
      for k = lo to hi - 1 do
        let i = order.(k) in
        let b = i * 6 and c = i * 3 in
        if bnd.(b) < !mnx then mnx := bnd.(b);
        if bnd.(b+1) < !mny then mny := bnd.(b+1);
        if bnd.(b+2) < !mnz then mnz := bnd.(b+2);
        if bnd.(b+3) > !mxx then mxx := bnd.(b+3);
        if bnd.(b+4) > !mxy then mxy := bnd.(b+4);
        if bnd.(b+5) > !mxz then mxz := bnd.(b+5);
        if cen.(c) < !cmnx then cmnx := cen.(c);
        if cen.(c+1) < !cmny then cmny := cen.(c+1);
        if cen.(c+2) < !cmnz then cmnz := cen.(c+2);
        if cen.(c) > !cmxx then cmxx := cen.(c);
        if cen.(c+1) > !cmxy then cmxy := cen.(c+1);
        if cen.(c+2) > !cmxz then cmxz := cen.(c+2)
      done;
      let ex = !cmxx -. !cmnx and ey = !cmxy -. !cmny
      and ez = !cmxz -. !cmnz in
      let axis = if ex >= ey && ex >= ez then 0
                 else if ey >= ez then 1 else 2 in
      let ext = if axis = 0 then ex else if axis = 1 then ey
                else ez in
      if ext <= 1e-12 then HLeaf (lo, hi - lo)
      else begin
        let sub_arr = Array.sub order lo (hi - lo) in
        Array.sort (fun a b ->
          let ca = cen.(a * 3 + axis) and cb = cen.(b * 3 + axis) in
          if ca < cb then -1 else if ca > cb then 1 else 0) sub_arr;
        Array.blit sub_arr 0 order lo (hi - lo);
        let mid = (lo + hi) / 2 in
        HNode (v3 !mnx !mny !mnz, v3 !mxx !mxy !mxz,
               build lo mid, build mid hi)
      end
    end in
  hair_tree := if n = 0 then None else Some (build 0 n);
  hair_tree_dirty := false

(* ray vs strand piece: upstream touch() (d unit): s clamped to
   [0,1] (endpoint caps), t > 2r, h = -sign((d x e1).q) * |q|/r *)
let ray_hair s o d =
  let e1 = mul s.haxis s.hlen in
  let w = sub o s.hp0 in
  let b = dot d e1 and c = dot e1 e1 in
  let f = dot d w and e = dot e1 w in
  let u = clamp ((e -. b *. f) /. (c -. b *. b)) 0. 1. in
  let t = u *. b -. f in
  let q = sub (add w (mul d t)) (mul e1 u) in
  let q2 = len2 q in
  let r = s.hradius +. (s.hradius2 -. s.hradius) *. u in
  if not (q2 < r *. r && t > 2. *. r) then None
  else
    let side = dot (cross d e1) q in
    let h = sqrt q2 /. r in
    Some (t, u, if side > 0. then -.h else h)

(* upstream hair traverse closest hit, coplanar tie rule
   verbatim (render.rt traverse/above): far = t*(1-/+1e-9) by
   the sign of cross(e1,e2).d with the strand tri e1 = axis*len,
   e2 = (r0, r1-r0, 0); cell = bits(far)>>19; a hit in a nearer
   cell wins, in the same cell the strand of the later part
   (higher hmat, upstream attrs.mat) wins, of the same part the
   lower original segment number; the search bound widens to
   far*(1+2e-9) capped by tmax. Multi-coat exact ties are
   therefore deterministic. C side landed round 19
   integration: same rule, mat from hair flat slot 23. *)
let intersect_hair o d tmax =
  materialize_hair ();
  if !hair_tree_dirty then build_hair_tree ();
  match !hair_tree with
  | None -> None
  | Some root ->
    let invd = v3 (1. /. d.x) (1. /. d.y) (1. /. d.z) in
    let bound = ref tmax and res = ref None in
    let cell_best = ref Int64.max_int and was_best = ref max_int in
    let mat_best = ref (-1) in
    let rec walk = function
      | HLeaf (start, count) ->
        for k = start to start + count - 1 do
          let i = !hair_order.(k) in
          match ray_hair !hair_segs.(i) o d with
          | Some (t, u, h) when t < !bound ->
            let sg = !hair_segs.(i) in
            let e1 = mul sg.haxis sg.hlen in
            let r0 = sg.hradius and dr = sg.hradius2 -. sg.hradius in
            (* cross(e1, (r0, dr, 0)).d *)
            let cx = -.e1.z *. dr and cy = e1.z *. r0 in
            let cz = e1.x *. dr -. e1.y *. r0 in
            let far = t *. (if cx *. d.x +. cy *. d.y +. cz *. d.z < 0.
                            then 1. -. 1e-9 else 1. +. 1e-9) in
            let cell = Int64.shift_right_logical
                         (Int64.bits_of_float far) 19 in
            if cell < !cell_best
               || (cell = !cell_best && !res <> None
                   && (sg.hmat > !mat_best
                       || (sg.hmat = !mat_best && i < !was_best)))
            then begin
              cell_best := cell; was_best := i; mat_best := sg.hmat;
              bound := min tmax (far *. (1. +. 2e-9));
              res := Some (t, i, u, h)
            end
          | _ -> ()
        done
      | HNode (lo, hi, l, r) ->
        if ray_box lo hi o invd !bound then begin walk l; walk r end in
    walk root;
    !res

(* ---- coat generation (upstream grow/comb/dice/toss/waves/dark,
   wind blow/swirl). Scalar v3 for upstream f64x4 lanes. ---- *)
(* upstream lang.rt Air, split for call-site compatibility:
   [air] is the existing set_air record (wind/gust/time/unit, hair
   blow/swirl); [air_particles] carries the weather fields
   (much falls 0..1+, size 1 as usual, rain not snow, lit = lights
   light the fog, low = ground-blown snow as fog per scene unit,
   wet 0..1, fps). Internally merged into [air_full].
   blender_common wiring (after the existing set_air call):
     Render.set_air_particles
       { Render.much = scene.air_much; size = scene.air_size;
         rain = scene.air_rain; lit = scene.air_lit;
         low = scene.air_low; wet = scene.air_wet;
         fps = scene.air_fps } *)
type air = { wind : v3; gust : float; atime : float; aunit : float }
let default_air = { wind = zero; gust = 0.4; atime = 0.; aunit = 1. }

type air_particles = {
  much : float; size : float; rain : bool;
  lit : bool; low : float; wet : float; fps : float; shutter : float;
}
let default_air_particles = {
  much = 0.; size = 1.; rain = false;
  lit = false; low = 0.; wet = 0.; fps = 0.; shutter = 0.;
}

type air_full = {
  much : float; size : float; rain : bool;
  wind : v3; gust : float; lit : bool;
  low : float; wet : float;
  atime : float; fps : float; aunit : float; shutter : float;
}
let air_ref = ref {
  much = 0.; size = 1.; rain = false;
  wind = zero; gust = 0.4; lit = false;
  low = 0.; wet = 0.; atime = 0.; fps = 0.; aunit = 1.; shutter = 0.;
}
(* upstream shutter moments (cli.rt render_frame): moment index
   offsets the pixel seed by moment*0x5851F42D4C957F2D and is the
   drift seed; rows blend pre-denoise, mean on the last moment *)
let moment_state = ref (0, true, 1)
let set_moment j last n = moment_state := (j, last, n)
(* upstream 1.3.2 two passes + stored light (render.rt Ctx::spots):
   the first pass (some samples) fills spots with what light leaves
   diffuse places seen at bounce 1; second-pass paths that have
   scattered widely end at a known spot. Words are int64: low 40
   bits light sum (x4096, exposure-scaled), high bits count / two
   place marks. OCaml rows are forked, so each row chunk keeps its
   own spots (interleaved rows: whole picture, sparser); the C
   batch path shares one atomic table across threads. *)
let spot_words : int64 array ref = ref [||]
let spot_known = ref 0 (* 0 = recording pass, 4 = using pass *)
let spot_exp = ref 0. (* upstream Ctx::exp *)
let film_flag = ref false
let set_film b = film_flag := b
let spot_sums_mask = 0xFFFFFFFFFFL
let spot_at p ng far =
  let words = !spot_words in
  let e = Int64.to_int
            (Int64.logand
               (Int64.shift_right_logical
                  (Int64.bits_of_float (max (far *. 0.05) 1e-9)) 52)
               2047L) in
  let k = Int64.float_of_bits
            (Int64.shift_left
               (Int64.of_int (2046 - min e 2045)) 52) in
  let h = ref (Int64.of_int e) in
  let at = [| p.x *. k +. 0.371; ng.x *. 1.4 +. 0.5;
              p.y *. k +. 0.371; ng.y *. 1.4 +. 0.5;
              p.z *. k +. 0.371; ng.z *. 1.4 +. 0.5 |] in
  Array.iter (fun v ->
    h := Int64.mul
           (Int64.logxor !h
              (Int64.of_float (floor v)))
           0x9E3779B97F4A7C15L;
    h := Int64.logxor !h (Int64.shift_right_logical !h 29)) at;
  let n = Array.length words / 3 in
  let idx = Int64.to_int
              (Int64.unsigned_rem !h (Int64.of_int n)) * 3 in
  (idx, !h)
let spot_light (idx, mark) =
  let words = !spot_words in
  let a = words.(idx) and b = words.(idx + 1)
  and c = words.(idx + 2) in
  let n = Int64.shift_right_logical a 40 in
  if n < Int64.of_int !spot_known
     || Int64.logand b (Int64.lognot spot_sums_mask)
        <> Int64.mul (Int64.logand mark
                        (Int64.lognot spot_sums_mask)) n
     || Int64.logand c (Int64.lognot spot_sums_mask)
        <> Int64.mul (Int64.logand
                        (Int64.shift_left mark 24)
                        (Int64.lognot spot_sums_mask)) n
  then None
  else
    let f v = Int64.to_float (Int64.logand v spot_sums_mask) in
    Some (mul (v3 (f a) (f b) (f c))
            (1. /. (Int64.to_float n *. 4096. *. !spot_exp)))
let spot_deposit (idx, mark) was by l =
  let words = !spot_words in
  let v = sub l was in
  let dep i vv bb mk =
    let q = if bb = 0. then 0.
            else clamp (vv /. bb *. !spot_exp) 0. 4000. in
    let q = if Float.is_finite q then q else 0. in
    words.(idx + i) <- Int64.add words.(idx + i)
                         (Int64.add mk
                            (Int64.of_float (q *. 4096. +. 0.5))) in
  dep 0 v.x by.x (Int64.shift_left 1L 40);
  dep 1 v.y by.y (Int64.logand mark
                    (Int64.lognot spot_sums_mask));
  dep 2 v.z by.z (Int64.logand (Int64.shift_left mark 24)
                    (Int64.lognot spot_sums_mask))
(* upstream worth(): direct light too dim to see is sampled
   rarely and scaled up, instead of a shadow ray every time *)
let worth v bounce fur rng =
  let much = max_comp v *. !spot_exp
             *. (if fur then 10. else 20.) in
  if (bounce = 0 && not fur) || much >= 1. || !spot_exp <= 0.
  then 1.
  else if rng_f rng < much then 1. /. much
  else 0.
let moment_sum : float array option ref = ref None
let set_air (a : air) =
  air_ref := { !air_ref with wind = a.wind; gust = a.gust;
               atime = a.atime; aunit = a.aunit }
let set_air_particles (p : air_particles) =
  air_ref := { !air_ref with much = p.much; size = p.size;
               rain = p.rain; lit = p.lit; low = p.low;
               wet = p.wet; fps = p.fps; shutter = p.shutter }

(* upstream norm_in: zero vector normalises to +z, not zero *)
let norm_in a =
  let l = len a in if l > 1e-300 then mul a (1. /. l) else v3 0. 0. 1.

(* upstream ahead(): Henyey-Greenstein g=0.8 mixed with isotropic,
   k of it goes on ahead; share per unit solid angle at cosine c *)
let ahead c k =
  let hg = 0.8 in
  let q = 1. +. hg *. hg -. 2. *. hg *. c in
  (1. -. k +. k *. (1. -. hg *. hg) /. (q *. sqrt q)) /. (4. *. pi)

let hash32 x =
  let open Int32 in
  let x = logxor x (shift_right_logical x 16) in
  let x = mul x 0x7feb352dl in
  let x = logxor x (shift_right_logical x 15) in
  let x = mul x 0x846ca68bl in
  logxor x (shift_right_logical x 16)

let dice s =
  s := hash32 (Int32.add !s 0x9E3779B9l);
  Int64.to_float (Int64.logand (Int64.of_int32 !s) 0xffffffffL)
  *. 2.3283064365386963e-10
(* upstream toss: dice in x, y, z order; sequential lets,
   OCaml argument evaluation order would permute them *)
let toss s =
  let x = dice s -. 0.5 in
  let y = dice s -. 0.5 in
  let z = dice s -. 0.5 in
  v3 x y z
let mad3 p d k = add p (mul d k)
let flat3 x n = mad3 x n (-.dot x n)
let unit3 x = mul x (1. /. sqrt (dot x x +. 1e-60))
let waves x = snd (value_noise x)
let dark c k =
  let c = vmin c (splat 1.) in
  let y = v3 ((1. -. c.x) /. (1. +. c.x)) ((1. -. c.y) /. (1. +. c.y))
             ((1. -. c.z) /. (1. +. c.z)) in
  vmin (mul (had y (add (splat 0.87) (mul (had y y) 0.13))) k) (splat 1.)
let bright e =
  v3 (1. -. e.x *. e.x) (1. -. e.y *. e.y) (1. -. e.z *. e.z)
(* upstream hair shadow traverse: every strand met multiplies
   bright(tip)*THROUGH into the transmittance (order-free),
   blocking outright under 1e-2. Not an iterative closest-hit
   walk: overlapping strands at one t all count. *)
let shadow_hair o d tmax tr0 =
  materialize_hair ();
  if !hair_tree_dirty then build_hair_tree ();
  match !hair_tree with
  | None -> tr0
  | Some root ->
    let invd = v3 (1. /. d.x) (1. /. d.y) (1. /. d.z) in
    let tr = ref tr0 and blocked = ref false in
    let rec walk = function
      | HLeaf (start, count) ->
        for k = start to start + count - 1 do
          if not !blocked then begin
            let i = !hair_order.(k) in
            match ray_hair !hair_segs.(i) o d with
            | Some (t, _, _) when t < tmax ->
              let seg = !hair_segs.(i) in
              let tint = if seg.hdark then bright seg.hcolor2
                         else seg.hcolor2 in
              tr := had !tr (mul tint 0.5);
              if max_comp !tr < 1e-2 then blocked := true
            | _ -> ()
          end
        done
      | HNode (lo, hi, l, r) ->
        if not !blocked && ray_box lo hi o invd tmax then begin
          walk l; walk r
        end in
    walk root;
    if !blocked then zero else !tr

let frame3 e1 e2 =
  let x = norm e1 and z = norm (cross e1 e2) in (x, cross z x, z)
let turned3 v (fx, fy, fz) (tx, ty, tz) =
  add (add (mul tx (dot v fx)) (mul ty (dot v fy))) (mul tz (dot v fz))
let on_tri p u v =
  add (add (mul p.(0) (1. -. u -. v)) (mul p.(1) u)) (mul p.(2) v)

(* upstream blow/swirl: wind velocity near p (metres) at time t *)
let blow a p t =
  let now = ref (zero, a.wind) in
  for k = 1 to 4 do
    let kf = float_of_int k in
    let s = len a.wind in
    let (c, z) = (cos (kf *. 2.4), sin (kf *. 2.4)) in
    let way = unit3 (mad3 (v3 z c (0.5 *. c *. z)) a.wind
                       (0.8 /. (s +. 0.5))) in
    let w = kf *. (s *. 0.3 +. 0.8) in
    let arg = dot (v3 c z (0.6 *. c)) p *. kf *. 0.5 -. w *. t
              +. kf *. 1.7 in
    let (c, z) = (cos arg, sin arg) in
    let much = a.gust *. (0.35 +. 0.45 *. s) /. kf in
    let (disp, vel) = !now in
    now := (mad3 disp way (-.much /. w *. z), mad3 vel way (much *. c))
  done;
  !now

let threads_want = ref 0 (* 0 = auto (cores), upstream threads=0 *)
let core_count () =
  match Sys.getenv_opt "BOB_THREADS" with
  | Some v -> (try max 1 (min 256 (int_of_string v)) with _ -> 1)
  | None ->
    (try
       let ic = open_in "/proc/cpuinfo" in
       let n = ref 0 in
       (try while true do
          let line = input_line ic in
          if String.length line >= 9
             && String.sub line 0 9 = "processor" then incr n
        done with End_of_file -> ());
       close_in ic;
       if !n > 0 then min !n 256 else 1
     with _ -> 1)

(* upstream grow(): strands for every material with fur, as the
   camera needs them (LOD: far strands fewer/wider, none much
   thinner than a pixel). [rest] optionally gives rest-pose tris
   parallel to bvh.tris (bind); [ortho] = Some (ortho_h, tan_half)
   for an ortho camera (upstream far = ortho_h/tan_half).
   Fur must be combed (comb_fur) first, as upstream pieces() does.
   Returns segments; call set_hair on them (grow_hair does both). *)
let make_strands_range bvh mats cam_pos ortho rest lo hi =
  let segs = ref [] in
  let a = !air_ref in
  let air_on = a.wind <> zero in
  for i = lo to hi - 1 do
    let t = bvh.tris.(i) in
    let ex = extra_of t.mat in
    match ex.fur with
    | None -> ()
    | Some f ->
      let length = f.num.(0) and density = f.num.(1)
      and thick = f.num.(2) and lift = f.num.(3)
      and clump = f.num.(4) and curl = f.num.(5)
      and jitter = f.num.(6) in
      let now = [| t.p0; add t.p0 t.e1; add t.p0 t.e2 |] in
      let rest_tri = match rest with
        | Some r when i < Array.length r -> r.(i) | _ -> now in
      let r1 = sub rest_tri.(1) rest_tri.(0) in
      let r2 = sub rest_tri.(2) rest_tri.(0) in
      let from = frame3 r1 r2 and to_ = frame3 t.e1 t.e2 in
      let s = ref (hash32 (Int32.of_int (i - f.first))) in
      let n = int_of_float (len (cross r1 r2) *. 0.5 *. density
                            +. dice s) in
      let start = toss s in
      for k = 0 to n - 1 do
        let q = mad3 start (v3 0.7548776662 0.5698402910 0.)
                  (float_of_int k) in
        let q = v3 (fract q.x) (fract q.y) 0. in
        let (u, v) = if q.x +. q.y > 1. then (1. -. q.x, 1. -. q.y)
                     else (q.x, q.y) in
        let s = ref (Int32.logxor !s (hash32 (Int32.of_int (k + 1)))) in
        let last = dice s in
        let root = on_tri now u v in
        let far = match ortho with
          | Some (ortho_h, tan_half) -> ortho_h /. tan_half
          | None -> len (sub root cam_pos) in
        let nrm = norm (on_tri [| t.n0; t.n1; t.n2 |] u v) in
        let pixel = !pix_angle *. far
                    *. clamp (5. *. dot nrm (sub root cam_pos) /. far)
                         1. 4. in
        let some = min (thick /. (0.5 *. pixel)) 1. in
        if last <= some then begin
          let skin =
            if f.fcolor.x < 0. then
              (let (mm, _, _, _) = material_at mats.(t.mat) ex
                     t i root nrm (neg nrm) 0. u v in mm).base
            else f.fcolor in
          let tip = if f.ftip.x < 0. then skin else f.ftip in
          let r = 0.5 *. thick /. some
                  *. (if some < 1.
                      then min (5.5 *. (1. -. last /. some)) 1.1
                      else 1.) in
          let p = sub (on_tri rest_tri u v) f.mid in
          let n_rest = turned3 nrm to_ from in
          let lean = ref (mul (mad3 (waves (mul p (0.4 /. length)))
                                  (toss s) 0.8) jitter) in
          let vary = ref (mul (toss s) (jitter *. 0.7)) in
          let pull = ref zero in
          let size = ref (length *. 0.22) in
          while !size < length do
            let q = add (mul p (1. /. !size)) (splat 0.31) in
            let q = mad3 q (waves (mul q 0.6)) 0.8 in
            let q = v3 (floor q.x) (floor q.y) (floor q.z) in
            let z = waves (mul q 7.37) in
            pull := mad3 !pull
                      (sub (sub (mul (mad3 (add q (splat 0.19)) z 0.4)
                                   !size) p) !pull)
                      (clump *. (1. -. 0.6 *. !size /. length));
            lean := mad3 !lean z (clump *. 0.4);
            vary := mad3 !vary z (clump *. 0.2);
            size := !size *. 3.2
          done;
          let pull = flat3 !pull n_rest and vary = !vary in
          let d = unit3 (mad3 (flat3 (mad3 (mul f.lie (1. -. lift))
                                         !lean 0.4) n_rest)
                            n_rest (0.05 +. lift)) in
          let base = dark skin (1. +. vary.y) in
          let tipd = sub (dark tip (1. +. vary.y)) base in
          let (b1, b2) = onb d in
          let bend =
            if air_on then
              let s = snd (blow a (mul root a.aunit) a.atime) in
              let kk = 0.2 *. len s in
              let kk = kk *. (1. +. 0.25
                        *. sin (a.atime *. (18. +. 14. *. vary.x)
                                +. vary.z *. 30.)) in
              let x = turned3 (norm s) to_ from in
              mul (mad3 x n_rest (0.15 -. min (dot x n_rest) 0.))
                (1.4 *. kk /. (1. +. kk))
            else d in
          let long = length *. (1. +. vary.x) in
          let nsegs = int_of_float
                        (min (2. +. length /. (6. *. pixel))
                           (4. +. curl *. 10.)) in
          let p0 = ref root in
          let way = ref (turned3 d from to_) in
          let x = ref 0. in
          for j = 1 to nsegs do
            let y = float_of_int j /. float_of_int nsegs in
            let ang = vary.z *. 20.
                      +. y *. 2. *. pi *. (1. +. 2. *. curl) in
            let coil = add (mul b1 (cos ang)) (mul b2 (sin ang)) in
            let pp = mad3 (mad3 (mul d (long *. y))
                             (mad3 pull coil (long *. curl *. 0.12))
                             (y *. (1.9 -. y)))
                       f.lie (long *. 0.25 *. y *. y) in
            let pp = if air_on
                     then mul (unit3 (mad3 pp bend (long *. y *. y)))
                            (long *. y)
                     else pp in
            let e = sub (add root (turned3 pp from to_)) !p0 in
            let elen = len e in
            if elen > 1e-12 then begin
              let end_ = unit3 (mad3 (mul (unit3 e) 1.5) !way (-0.5)) in
              let at_x xx = r *. (1. -. 0.8 *. xx *. xx) in
              (* upstream: base dark in n2, tip dark pack()ed 10-bit
                 in edge; bright() after the lerp at the hit *)
              let pack10 c =
                let q v = float_of_int
                            (min (int_of_float (v *. 1023.)) 1023)
                          /. 1023. in
                v3 (q c.x) (q c.y) (q c.z) in
              segs := { hp0 = !p0; haxis = mul e (1. /. elen);
                        hlen = elen; hradius = at_x !x;
                        hradius2 = at_x y;
                        hcolor = mad3 base tipd !x;
                        hcolor2 = pack10 (mad3 base tipd y);
                        hdark = true;
                        hrough = mats.(t.mat).rough;
                        hway0 = !way; hway1 = end_;
                        hmat = t.mat } :: !segs;
              p0 := add !p0 e; way := end_; x := y
            end
          done
        end
      done
  done;
  Array.of_list (List.rev !segs)

(* Parallel grow: tri ranges balanced by candidate count
   (area*density), forked workers, chunks concatenated in tri
   order. Per-tri seeds do not depend on chunking, so the
   segment array is identical to the serial grow. *)
external trace_grow : float array -> float array -> float array ->
  int array -> float array = "caml_trace_grow"
(* C grow (trace_kernel.c caml_trace_grow): make_strands_range
   verbatim into flat 32-double segs, pthread ranges. Eligible
   when rest=None and every fur material's skin is the
   eval_pattern fast-path base (or an explicit fur colour);
   otherwise the OCaml grow below runs unchanged.
   BOB_GROW_C=0 forces the OCaml grow (differential). *)
let grow_c bvh mats cam_pos ortho =
  if Sys.getenv_opt "BOB_GROW_C" = Some "0" then None
  else begin
    let ntri = Array.length bvh.tris in
    let nmat = Array.length mats in
    let eligible = ref true in
    for mi = 0 to nmat - 1 do
      let ex = extra_of mi in
      (* C grow fills hair flat slot 23 (hmat) since round 18,
         so dirt scenes grow in C too *)
      match ex.fur with
      | None -> ()
      | Some f ->
        if f.fcolor.x < 0.
           && not (ex.shader = 0 && ex.wear <= 0.
                   && ex.rough_var <= 0. && ex.fin <= 1
                   && not (Array.exists (fun i -> i <> 0) ex.ti))
        then eligible := false
    done;
    if not !eligible then None
    else begin
      let tris = Array.create_float (ntri * 19) in
      Array.iteri (fun i t ->
        let b = i * 19 in
        let put3 o v =
          tris.(o) <- v.x; tris.(o+1) <- v.y; tris.(o+2) <- v.z in
        put3 b t.p0; put3 (b+3) t.e1; put3 (b+6) t.e2;
        put3 (b+9) t.n0; put3 (b+12) t.n1; put3 (b+15) t.n2;
        tris.(b+18) <- float_of_int t.mat) bvh.tris;
      let fur = Array.make (nmat * 25) 0. in
      for mi = 0 to nmat - 1 do
        let ex = extra_of mi in
        match ex.fur with
        | None -> ()
        | Some f ->
          let b = mi * 25 in
          fur.(b) <- 1.;
          for j = 0 to 6 do fur.(b+1+j) <- f.num.(j) done;
          let put3 o v =
            fur.(o) <- v.x; fur.(o+1) <- v.y; fur.(o+2) <- v.z in
          put3 (b+8) f.lie; put3 (b+11) f.fcolor;
          put3 (b+14) f.ftip; put3 (b+17) f.mid;
          fur.(b+20) <- float_of_int f.first;
          put3 (b+21) mats.(mi).base;
          fur.(b+24) <- mats.(mi).rough
      done;
      let a = !air_ref in
      let (oflag, oh, oth) = match ortho with
        | Some (h, th) -> (1., h, th) | None -> (0., 0., 1.) in
      let params = [| cam_pos.x; cam_pos.y; cam_pos.z;
                      !pix_angle; oflag; oh; oth;
                      a.wind.x; a.wind.y; a.wind.z;
                      a.gust; a.atime; a.aunit |] in
      let want = if !threads_want > 0 then min !threads_want 256
                 else core_count () in
      let flat = trace_grow tris fur params [| ntri; nmat; want |] in
      if Array.length flat = 0 then None else Some flat
    end
  end
let make_strands bvh mats cam_pos ortho rest =
  let ntri = Array.length bvh.tris in
  let weight = Array.create_float ntri in
  let total = ref 0. in
  for i = 0 to ntri - 1 do
    let t = bvh.tris.(i) in
    (match (extra_of t.mat).fur with
     | None -> ()
     | Some f ->
       let w = len (cross t.e1 t.e2) *. 0.5 *. f.num.(1) in
       weight.(i) <- w; total := !total +. w)
  done;
  let want = if !threads_want > 0 then min !threads_want 256
             else core_count () in
  if !total < 20000. || want <= 1 || ntri < 8 then
    make_strands_range bvh mats cam_pos ortho rest 0 ntri
  else begin
    let nworkers = min want ntri in
    let bounds = Array.make (nworkers + 1) ntri in
    bounds.(0) <- 0;
    let acc = ref 0. and k = ref 1 in
    for i = 0 to ntri - 1 do
      acc := !acc +. weight.(i);
      while !k < nworkers
            && !acc >= !total *. float_of_int !k
                        /. float_of_int nworkers do
        bounds.(!k) <- i + 1; incr k
      done
    done;
    flush stdout; flush stderr;
    let jobs = List.init nworkers (fun j ->
      let lo = bounds.(j) and hi = bounds.(j + 1) in
      if lo >= hi then (lo, hi, "", -1)
      else begin
        let file = Filename.temp_file "bob-hair-" ".bin" in
        match Unix.fork () with
        | 0 ->
          (try
             let r = make_strands_range bvh mats cam_pos ortho
                       rest lo hi in
             let oc = open_out_bin file in
             Marshal.to_channel oc r [];
             flush oc; close_out oc;
             Unix._exit 0
           with _ -> Unix._exit 1)
        | pid -> (lo, hi, file, pid)
      end) in
    let parts = List.map (fun (lo, hi, file, pid) ->
      if pid < 0 then [||]
      else begin
        let ok = try
            match snd (Unix.waitpid [] pid) with
            | Unix.WEXITED 0 -> true | _ -> false
          with _ -> false in
        let r = if ok then
            (try
               let ic = open_in_bin file in
               let r : hair_seg array = Marshal.from_channel ic in
               close_in ic; Some r
             with _ -> None)
          else None in
        (try Sys.remove file with _ -> ());
        match r with
        | Some r -> r
        | None ->
          Printf.eprintf
            "warning: hair grow worker failed; recomputing chunk\n%!";
          make_strands_range bvh mats cam_pos ortho rest lo hi
      end) jobs in
    Array.concat parts
  end

(* rest tris for grow, derived from tri_rest when the caller
   passes none: Some only when a fur triangle's material has
   rest records (upstream grow rest = mt.rest>0 records else
   the current corners); non-rest fur tris keep their current
   corners in the array. *)
let grow_rest_of bvh =
  let any = ref false in
  Array.iteri (fun i t ->
    let ex = extra_of t.mat in
    if ex.fur <> None && ex.rest && rest_tri_of i <> None
    then any := true) bvh.tris;
  if not !any then None
  else Some (Array.mapi (fun i t ->
    let ex = extra_of t.mat in
    match (if ex.rest then rest_tri_of i else None) with
    | Some (a, b, c) -> [| a; b; c |]
    | None -> [| t.p0; add t.p0 t.e1; add t.p0 t.e2 |]) bvh.tris)
let grow_hair bvh mats cam_pos ortho rest =
  let rest = match rest with
    | Some _ -> rest | None -> grow_rest_of bvh in
  match (match rest with
         | None -> grow_c bvh mats cam_pos ortho
         | Some _ -> None) with
  | Some flat ->
    hair_flat := flat;
    hair_segs := [||];
    hair_tree := None;
    hair_order := [||];
    hair_tree_dirty := true;
    [||]
  | None ->
    let segs = make_strands bvh mats cam_pos ortho rest in
    set_hair segs;
    segs

(* upstream Bvh::build tri order (render.rt split/boxed/Bin):
   f32 boxes rounded outward, binned SAH 12 bins, partition by
   swapping. grow() walks tris in this order, so strand order
   (and coat looks) follow it; our render BVH order is its own. *)
let bvh_order tris =
  let f32 x = Int32.float_of_bits (Int32.bits_of_float x) in
  let below x =
    let y = f32 x in
    let b = Int32.bits_of_float y in
    if y > 0. then Int32.float_of_bits (Int32.sub b 1l)
    else if y < 0. then Int32.float_of_bits (Int32.add b 1l)
    else Int32.float_of_bits 0x80000001l in
  let none_bin () = Array.make 8 1e30 in
  let both a b = Array.init 8 (fun i -> min a.(i) b.(i)) in
  let middle b = Array.init 8 (fun i ->
    f32 (b.(i) -. b.((i + 4) mod 8))) in
  let boxed p n =
    [| below p.x; below p.y; below p.z; n;
       below (-.p.x); below (-.p.y); below (-.p.z); n |] in
  let area b =
    let x = -.b.(0) -. b.(4) and y = -.b.(1) -. b.(5)
    and z = -.b.(2) -. b.(6) in
    if x < 0. then 0. else x *. y +. y *. z +. z *. x in
  let n = Array.length tris in
  let boxes = Array.make n (none_bin ()) in
  let all = ref (none_bin ()) and mids = ref (none_bin ()) in
  for i = 0 to n - 1 do
    let t = tris.(i) in
    let num = Int32.float_of_bits
      (Int32.logxor (Int32.of_int i) 0x40000000l) in
    let b = both (both (boxed t.p0 num)
                    (boxed (add t.p0 t.e1) num))
              (boxed (add t.p0 t.e2) num) in
    boxes.(i) <- b;
    all := both !all b;
    mids := both !mids (middle b)
  done;
  let stack = ref [(0, n, 0, (!all, !mids))] in
  while !stack <> [] do
    let (s, e, deep, (all_b, mids_b)) = List.hd !stack in
    stack := List.tl !stack;
    let count = e - s in
    if count > 4 then begin
      let size = Array.init 8 (fun i ->
        f32 (-.mids_b.((i + 4) mod 8) -. mids_b.(i))) in
      let scale = Array.map (fun x ->
        if x > f32 1e-12 then f32 (12. /. x) else 0.) size in
      let place b =
        let m = middle b in
        Array.init 8 (fun i ->
          f32 (f32 (f32 (m.(i) -. mids_b.(i)) *. scale.(i))
               +. 2048.)) in
      let bin_of at axis =
        min (Int32.to_int
               (Int32.logand
                  (Int32.shift_right_logical
                     (Int32.bits_of_float at.(axis)) 12) 15l)) 11 in
      let bins = Array.init 36 (fun _ -> (none_bin (), 0, none_bin ())) in
      let step = count / 16384 + 1 in
      let seen = ref 0 in
      let i = ref s in
      while !i < e do
        let bx = boxes.(!i) in
        let at = place bx in
        i := !i + step; incr seen;
        for axis = 0 to 2 do
          let k = bin_of at axis + axis * 12 in
          let (b0, cnt, b2) = bins.(k) in
          bins.(k) <- (both b0 bx, cnt + 1, b2)
        done
      done;
      let best_cost = ref 1e300 in
      let best_axis = ref 0 and best_split = ref 0 in
      let all_pref = ref (none_bin ()) in
      for axis = 0 to 2 do
        let first = axis * 12 in
        let suffix = ref (none_bin ()) in
        for b = 11 downto 0 do
          let (b0, cnt, _) = bins.(first + b) in
          suffix := both !suffix b0;
          bins.(first + b) <- (b0, cnt, !suffix)
        done;
        all_pref := none_bin ();
        let some = ref 0 in
        for split = 1 to 11 do
          let (one, more, _) = bins.(first + split - 1) in
          some := !some + more;
          if more > 0 && !some < !seen then begin
            all_pref := both !all_pref one;
            let (_, _, rest) = bins.(first + split) in
            let cost = area !all_pref *. float_of_int !some
              +. area rest *. float_of_int (!seen - !some) in
            if cost < !best_cost then begin
              best_cost := cost;
              best_axis := axis; best_split := split
            end
          end
        done
      done;
      let same = !best_cost >= 1e299 in
      if not ((same
               || !best_cost
                  >= area all_b *. float_of_int count *. 1.2)
              && count <= 16) then begin
        let half = if same || deep >= 40 then count / 2 else 0 in
        let mid = ref s and bnd = ref e in
        let sides = [| (none_bin (), none_bin ());
                       (none_bin (), none_bin ()) |] in
        while !mid < !bnd do
          let bx = boxes.(!mid) in
          let k = if half > 0 then (if !mid - s >= half then 1 else 0)
            else if bin_of (place bx) !best_axis >= !best_split
                 then 1 else 0 in
          let (sb, sm) = sides.(k) in
          sides.(k) <- (both sb bx, both sm (middle bx));
          if k = 0 then incr mid
          else begin
            decr bnd;
            let tmp = boxes.(!mid) in
            boxes.(!mid) <- boxes.(!bnd);
            boxes.(!bnd) <- tmp
          end
        done;
        stack := (!mid, e, deep + 1, sides.(1))
                 :: (s, !mid, deep + 1, sides.(0)) :: !stack
      end
    end
  done;
  Array.map (fun b ->
    Int32.to_int (Int32.logxor (Int32.bits_of_float b.(3))
                    0x40000000l)) boxes

(* ---- strands for a file (upstream 1.3.2 grow with much>0,
   coat.rt looks/tubes, render.rt coat_tone) ---- *)
(* Where a strand for a file goes through: a section of three
   corners, [slow] under [sp] and [sside] to each side of it.
   The piece up to there is as dark as [sdark], and [snear] the
   corner of the part's triangles nearest to the root.
   [sstrand] counts from 1, [sroot] is its first section. *)
type section = {
  sp : v3; slow : v3; sside : v3; sdark : v3;
  snear : int; sstrand : int; sroot : bool;
  (* barycentric place of the root on its triangle
     (upstream tools/fbx build.py adds Section.uv) *)
  suv : float * float;
}
(* The colour of a coat of the strands of a file that are as
   [dark] as grow says: brighter, as less light goes tube to
   tube. upstream: thin(low((1-y)*(1.3+y)/(1+y), 1)) *)
let coat_tone dark =
  let f y = min ((1. -. y) *. (1.3 +. y) /. (1. +. y)) 1. in
  v3 (f dark.x) (f dark.y) (f dark.z)
(* Which of [looks] is most like [c], and how far (coat.rt
   nearest: distance is V3::to, the length). *)
let coat_nearest looks c =
  let best = ref (0, 1e300) in
  Array.iteri (fun k x ->
    let d = len (sub c x) in
    if d < snd !best then best := (k, d)) looks;
  !best
(* How dark the strands are, or what is about the same: at
   most eight (coat.rt looks). *)
let coat_looks (hair : section array) =
  let looks = ref [] in
  let far = ref 0.045 and i = ref 0 in
  while !i < Array.length hair do
    let c = hair.(!i).sdark in
    incr i;
    if not hair.(!i - 1).sroot
       && snd (coat_nearest (Array.of_list (List.rev !looks)) c)
          > !far then begin
      looks := c :: !looks;
      if List.length !looks > 8 then begin
        looks := [];
        far := !far *. 1.4;
        i := 0
      end
    end
  done;
  Array.of_list (List.rev !looks)
(* upstream grow() with much > 0: about [much] strands to a
   unit of area go to the result, for a file (cli.rt coats).
   Same candidate walk as make_strands_range; the file
   differences are upstream's: some = min(much/density, 1),
   segs = int(2 + curl*2), r *= some^0.2, sections from the
   root (j = 0) with dark at the piece's middle, the flat
   section turned up to the light, radius 0 at the tip.
   [tris] is the one part at rest (tri order = tri_mesh
   order, so the seed and [snear] match upstream's
   at.edge - first); fur must be combed with first = 0.
   Skin colour goes through material_at as in the render
   grow, so shader/texture coats keep their colours. *)
let grow_sections much tris rest_tris order mats =
  let out = ref [] in
  let a = !air_ref in
  let air_on = a.wind <> zero in
  let count = ref 0 in
  (* upstream grow walks bvh.tris in BVH order; the seed and
     near still name the tri within the part *)
  for oi = 0 to Array.length order - 1 do
    let i = order.(oi) in
    let t = tris.(i) in
    let ex = extra_of t.mat in
    match ex.fur with
    | None -> ()
    | Some f ->
      let length = f.num.(0) and density = f.num.(1)
      and thick = f.num.(2) and lift = f.num.(3)
      and clump = f.num.(4) and curl = f.num.(5)
      and jitter = f.num.(6) in
      let now = [| t.p0; add t.p0 t.e1; add t.p0 t.e2 |] in
      let rest_tri = rest_tris.(i) in
      let r1 = sub rest_tri.(1) rest_tri.(0) in
      let r2 = sub rest_tri.(2) rest_tri.(0) in
      let from = frame3 r1 r2 and to_ = frame3 t.e1 t.e2 in
      let s = ref (hash32 (Int32.of_int (i - f.first))) in
      let n = int_of_float (len (cross r1 r2) *. 0.5 *. density
                            +. dice s) in
      let start = toss s in
      for k = 0 to n - 1 do
        let q = mad3 start (v3 0.7548776662 0.5698402910 0.)
                  (float_of_int k) in
        let q = v3 (fract q.x) (fract q.y) 0. in
        let (u, v) = if q.x +. q.y > 1. then (1. -. q.x, 1. -. q.y)
                     else (q.x, q.y) in
        let s = ref (Int32.logxor !s (hash32 (Int32.of_int (k + 1)))) in
        let last = dice s in
        let root = on_tri now u v in
        let nrm = norm (on_tri [| t.n0; t.n1; t.n2 |] u v) in
        let some = min (much /. density) 1. in
        if last <= some then begin
          let skin =
            if f.fcolor.x < 0. then
              (let (mm, _, _, _) = material_at mats.(t.mat) ex
                     t i root nrm (neg nrm) 0. u v in mm).base
            else f.fcolor in
          let tip = if f.ftip.x < 0. then skin else f.ftip in
          let r = 0.5 *. thick /. some
                  *. (if some < 1.
                      then min (5.5 *. (1. -. last /. some)) 1.1
                      else 1.) in
          (* not as wide as would hide as much *)
          let r = r *. (some ** 0.2) in
          let p = sub (on_tri rest_tri u v) f.mid in
          let n_rest = turned3 nrm to_ from in
          let lean = ref (mul (mad3 (waves (mul p (0.4 /. length)))
                                  (toss s) 0.8) jitter) in
          let vary = ref (mul (toss s) (jitter *. 0.7)) in
          let pull = ref zero in
          let size = ref (length *. 0.22) in
          while !size < length do
            let q = add (mul p (1. /. !size)) (splat 0.31) in
            let q = mad3 q (waves (mul q 0.6)) 0.8 in
            let q = v3 (floor q.x) (floor q.y) (floor q.z) in
            let z = waves (mul q 7.37) in
            pull := mad3 !pull
                      (sub (sub (mul (mad3 (add q (splat 0.19)) z 0.4)
                                   !size) p) !pull)
                      (clump *. (1. -. 0.6 *. !size /. length));
            lean := mad3 !lean z (clump *. 0.4);
            vary := mad3 !vary z (clump *. 0.2);
            size := !size *. 3.2
          done;
          let pull = flat3 !pull n_rest and vary = !vary in
          let d = unit3 (mad3 (flat3 (mad3 (mul f.lie (1. -. lift))
                                         !lean 0.4) n_rest)
                            n_rest (0.05 +. lift)) in
          let base = dark skin (1. +. vary.y) in
          let tipd = sub (dark tip (1. +. vary.y)) base in
          let (b1, b2) = onb d in
          let bend =
            if air_on then
              let s = snd (blow a (mul root a.aunit) a.atime) in
              let kk = 0.2 *. len s in
              let kk = kk *. (1. +. 0.25
                        *. sin (a.atime *. (18. +. 14. *. vary.x)
                                +. vary.z *. 30.)) in
              let x = turned3 (norm s) to_ from in
              mul (mad3 x n_rest (0.15 -. min (dot x n_rest) 0.))
                (1.4 *. kk /. (1. +. kk))
            else d in
          let long = length *. (1. +. vary.x) in
          let nsegs = int_of_float (2. +. curl *. 2.) in
          let p0 = ref root in
          let way = ref (turned3 d from to_) in
          let x = ref 0. in
          (* not along the strand, even if that stands on end *)
          let up = ref (add nrm (v3 0.01 0.02 0.03)) in
          let near = (i - f.first) * 3
                     + (if u +. v < 0.5 then 0
                        else if u > v then 1 else 2) in
          incr count;
          for j = 0 to nsegs do
            let y = float_of_int j /. float_of_int nsegs in
            let ang = vary.z *. 20.
                      +. y *. 2. *. pi *. (1. +. 2. *. curl) in
            let coil = add (mul b1 (cos ang)) (mul b2 (sin ang)) in
            let pp = mad3 (mad3 (mul d (long *. y))
                             (mad3 pull coil (long *. curl *. 0.12))
                             (y *. (1.9 -. y)))
                       f.lie (long *. 0.25 *. y *. y) in
            let pp = if air_on
                     then mul (unit3 (mad3 pp bend (long *. y *. y)))
                            (long *. y)
                     else pp in
            let e = sub (add root (turned3 pp from to_)) !p0 in
            let end_ = if j > 0
              then unit3 (mad3 (mul (unit3 e) 1.5) !way (-0.5))
              else !way in
            let at_x xx = r *. (1. -. 0.8 *. xx *. xx) in
            (* flat, turned so it looks up to the light as
               the skin does *)
            up := unit3 (flat3 !up end_);
            let rr = if j < nsegs then at_x y else 0. in
            out := { sp = add !p0 e;
                     slow = mul !up (-0.5 *. rr);
                     sside = mul (cross end_ !up) rr;
                     sdark = mad3 base tipd ((!x +. y) *. 0.5);
                     snear = near; sstrand = !count;
                     sroot = j = 0; suv = (u, v) } :: !out;
            p0 := add !p0 e; way := end_; x := y
          done
        end
      done
  done;
  Array.of_list (List.rev !out)

(* ---- HDRI environment importance sampling (upstream Env) ---- *)
type env_image = {
  ew : int; eh : int; epx : v3 array; ecdf : float array;
  estrength : float; erot : float;
}

let make_env w h px strength rot_deg =
  let n = min (Array.length px) (w * h) in
  let cdf = Array.make n 0. in
  let tot = ref 0. and weight = ref 0. in
  for i = 0 to n - 1 do
    if i mod w = 0 then
      weight := sin (pi *. (float_of_int (i / w) +. 0.5) /. float_of_int h);
    tot := !tot +. max (lum px.(i)) 0. *. !weight +. 1e-9;
    cdf.(i) <- !tot
  done;
  { ew = w; eh = h; epx = px; ecdf = cdf; estrength = strength;
    erot = rot_deg *. pi /. 180. }

let env_ref : env_image option ref = ref None
let set_env e = env_ref := e

let env_dir e fx fy =
  let th = pi *. fy /. float_of_int e.eh in
  let ph = (0.5 -. fx /. float_of_int e.ew) *. 2. *. pi +. e.erot in
  v3 (sin th *. cos ph) (sin th *. sin ph) (cos th)

let env_pix e d =
  let u = 0.5 -. (atan2 d.y d.x -. e.erot) /. (2. *. pi) in
  ((u -. floor u) *. float_of_int e.ew,
   acos (clamp d.z (-1.) 1.) /. pi *. float_of_int e.eh)

let env_le e (fx, fy) =
  let x0 = floor (fx -. 0.5) in
  let y0 = clamp (floor (fy -. 0.5)) 0. (float_of_int (e.eh - 1)) in
  let tx = fx -. 0.5 -. x0 in
  let ty = clamp (fy -. 0.5 -. y0) 0. 1. in
  let at x y =
    let xx = ((x mod e.ew) + e.ew) mod e.ew in
    let yy = min (int_of_float y) (e.eh - 1) in
    e.epx.(yy * e.ew + xx) in
  let xi = int_of_float x0 in
  mul (lerpv (lerpv (at xi y0) (at (xi+1) y0) tx)
             (lerpv (at xi (y0+.1.)) (at (xi+1) (y0+.1.)) tx) ty)
    e.estrength

let env_pdf e d (fx, fy) =
  let i = min (int_of_float fy) (e.eh - 1) * e.ew
          + min (int_of_float fx) (e.ew - 1) in
  let f = e.ecdf.(i) -. (if i > 0 then e.ecdf.(i-1) else 0.) in
  f /. e.ecdf.(Array.length e.ecdf - 1)
  *. float_of_int (Array.length e.ecdf)
  /. (2. *. pi *. pi *. max (sqrt (1. -. d.z *. d.z)) 1e-6)

let env_sample e rng =
  let total = e.ecdf.(Array.length e.ecdf - 1) in
  let u = rng_f rng *. total in
  let lo = ref 0 and hi = ref (Array.length e.ecdf - 1) in
  while !lo < !hi do
    let mid = (!lo + !hi) / 2 in
    if e.ecdf.(mid) < u then lo := mid + 1 else hi := mid
  done;
  env_dir e (rng_f rng +. float_of_int (!lo mod e.ew))
            (rng_f rng +. float_of_int (!lo / e.ew))


(* ------------------------------------------------------------------ lights *)

type light_kind = Sun | Area | Point | Spot

type light = {
  kind : light_kind; pos : v3; dir : v3; color : v3; power : float;
  radius : float; size : float; size2 : float; angle : float; blend : float;
  camera : bool; soft : int; (* upstream RLight.soft: 1 softbox, 2 window *)
}

let mk_light kind pos dir color power =
  { kind; pos; dir = norm dir; color; power; radius = 0.; size = 1.;
    size2 = 0.; angle = 60.; blend = 0.; camera = false; soft = 0 }

type rlight = {
  l : light; t : v3; b : v3; cos_out : float; cos_in : float;
  cos_max : float; le : v3;
}

(* upstream prep_light *)
let prep_light l =
  let dir = norm l.dir in
  let (t, b) =
    if l.size2 > 0. then
      let h = cross (v3 0. 0. 1.) dir in
      let t = if len h > 1e-6 then norm h else v3 1. 0. 0. in
      (t, cross dir t)
    else onb dir in
  let deg d = d *. pi /. 180. in
  let size = max l.size 1e-6 in
  let size2 = max (if l.size2 > 0. then l.size2 else l.size) 1e-6 in
  let cos_max = ref 1. and le = ref zero in
  (match l.kind with
   | Sun ->
     cos_max := cos (deg (clamp l.radius 0. 180. *. 0.5));
     let omega = 2. *. pi *. (1. -. !cos_max) in
     if omega > 1e-9 then le := mul l.color (max l.power 0. /. omega)
     else cos_max := 1.
   | Area -> le := mul l.color (max l.power 0. /. (pi *. size *. size2))
   | Point | Spot -> ());
  { l = { l with dir; size; size2; power = max l.power 0.;
                 radius = max l.radius 0. };
    t; b;
    cos_out = cos (deg (l.angle *. 0.5));
    cos_in = cos (deg (l.angle *. 0.5 *. (1. -. clamp l.blend 0. 1.)));
    cos_max = !cos_max; le = !le }

type light_sample = { wi : v3; dist : float; radiance : v3; pdf : float }

(* upstream glare: softbox (1) / window with bars (2) brightness
   across an area light, u v in -1..1, 1 on average *)
let glare soft u v =
  if soft = 0 then 1.
  else begin
    let f x = 1. -. x *. x *. x *. x in
    let k = f u *. f v *. 1.5625 in
    if soft = 1 then k
    else if min (abs_float u) (abs_float v) < 0.05 then 0.05 *. k
    else 1.13 *. k
  end

(* upstream sample_light; radiance already divided by pdf *)
(* scalar lanes, identical arithmetic to the v3 form *)
(* scratch: wi xyz, dist, radiance xyz, pdf *)
let ls_scratch = Array.make 8 0.
let sample_light_s rl p rng =
  let l = rl.l in
  match l.kind with
  | Sun ->
    let z = 1. -. rng_f rng *. (1. -. rl.cos_max) in
    let st = sqrt (max (1. -. z *. z) 0.) in
    let phi = 2. *. pi *. rng_f rng in
    let a = st *. cos phi and b = st *. sin phi in
    let x = rl.t.x *. a +. rl.b.x *. b -. l.dir.x *. z
    and y = rl.t.y *. a +. rl.b.y *. b -. l.dir.y *. z
    and zz = rl.t.z *. a +. rl.b.z *. b -. l.dir.z *. z in
    let ll = sqrt (x *. x +. y *. y +. zz *. zz) in
    let wi = if ll < 1e-300 then zero
             else let il = 1. /. ll in v3 (x *. il) (y *. il) (zz *. il) in
    let omega = 2. *. pi *. (1. -. rl.cos_max) in
    let pdf = if omega > 1e-9 then 1. /. omega else 0. in
    ls_scratch.(0) <- wi.x; ls_scratch.(1) <- wi.y;
    ls_scratch.(2) <- wi.z; ls_scratch.(3) <- 1e30;
    ls_scratch.(4) <- l.color.x *. l.power;
    ls_scratch.(5) <- l.color.y *. l.power;
    ls_scratch.(6) <- l.color.z *. l.power;
    ls_scratch.(7) <- pdf; true
  | Area ->
    let u = rng_f rng -. 0.5 in let v = rng_f rng -. 0.5 in
    let a = u *. l.size and b = v *. l.size2 in
    let dx = l.pos.x +. rl.t.x *. a +. rl.b.x *. b -. p.x
    and dy = l.pos.y +. rl.t.y *. a +. rl.b.y *. b -. p.y
    and dz = l.pos.z +. rl.t.z *. a +. rl.b.z *. b -. p.z in
    let dist2 = dx *. dx +. dy *. dy +. dz *. dz in
    let dist = sqrt dist2 in
    if dist < 1e-9 then false
    else
      let id = 1. /. dist in
      let wx = dx *. id and wy = dy *. id and wz = dz *. id in
      let cos_l = -.(wx *. l.dir.x +. wy *. l.dir.y +. wz *. l.dir.z) in
      if cos_l <= 1e-6 then false
      else begin
        let pdf = dist2 /. (cos_l *. l.size *. l.size2) in
        let ip = glare l.soft (u *. 2.) (v *. 2.) /. pdf in
        ls_scratch.(0) <- wx; ls_scratch.(1) <- wy;
        ls_scratch.(2) <- wz;
        ls_scratch.(3) <- dist *. (1. -. 1e-6) -. 1e-6;
        ls_scratch.(4) <- rl.le.x *. ip;
        ls_scratch.(5) <- rl.le.y *. ip;
        ls_scratch.(6) <- rl.le.z *. ip;
        ls_scratch.(7) <- pdf; true
      end
  | Point | Spot ->
    let (cx, cy, cz) =
      if l.radius <= 0. then (l.pos.x, l.pos.y, l.pos.z)
      else begin
        let u = rng_f rng *. 2. -. 1. in
        let phi = 2. *. pi *. rng_f rng in
        let st = sqrt (max (1. -. u *. u) 0.) in
        (l.pos.x +. st *. cos phi *. l.radius,
         l.pos.y +. st *. sin phi *. l.radius,
         l.pos.z +. u *. l.radius)
      end in
    let dx = cx -. p.x and dy = cy -. p.y and dz = cz -. p.z in
    let dist2 = max (dx *. dx +. dy *. dy +. dz *. dz) 1e-8 in
    let dist = sqrt dist2 in
    let id = 1. /. dist in
    let wx = dx *. id and wy = dy *. id and wz = dz *. id in
    let i0 = l.power /. (4. *. pi *. dist2) in
    let (ok, i) =
      if l.kind <> Spot then (true, i0)
      else begin
        let ca = -.wx *. l.dir.x +. -.wy *. l.dir.y
                 +. -.wz *. l.dir.z in
        if ca <= rl.cos_out then (false, i0)
        else
          let s = clamp ((ca -. rl.cos_out)
                         /. max (rl.cos_in -. rl.cos_out) 1e-6) 0. 1. in
          (true, i0 *. smooth_t s)
      end in
    if not ok then false
    else begin
      ls_scratch.(0) <- wx; ls_scratch.(1) <- wy;
      ls_scratch.(2) <- wz; ls_scratch.(3) <- dist -. 1e-4;
      ls_scratch.(4) <- l.color.x *. i;
      ls_scratch.(5) <- l.color.y *. i;
      ls_scratch.(6) <- l.color.z *. i;
      ls_scratch.(7) <- 0.; true
    end

(* upstream share(): about how much light a source may give at p
   against the others; never 0 where sample_light could give some.
   lam: 0 opaque, 1 SSS exit, >1 strand/flake (round). *)
let light_share rl m lam p n wo =
  let l = rl.l in
  let one x = clamp x 0. 1. in
  let sum c = c.x +. c.y +. c.z in
  let round = lam > 1 in
  let d = if l.kind = Sun then neg l.dir else sub l.pos p in
  let guess =
    if l.kind = Sun then
      sum l.color *. l.power *.
        (if round then 1.
         else one (sqrt (2. *. (1. -. rl.cos_max)) +. dot n d))
    else begin
      let reach = ref l.radius in
      let power = ref (l.power *. sum l.color /. (4. *. pi)) in
      let dead = ref false in
      if l.kind = Area then begin
        let cos = -. dot d l.dir in
        if cos <= 0. then dead := true
        else begin
          reach := 0.5 *. sqrt (l.size *. l.size
                                 +. l.size2 *. l.size2);
          power := sum rl.le *. l.size *. l.size2
                   *. (cos +. 0.1 *. !reach)
                   /. sqrt (len2 d +. !reach *. !reach)
        end
      end;
      if !dead then 0.
      else begin
        let dist2 = max (len2 d) 1e-8 +. !reach *. !reach in
        let dist = sqrt dist2 in
        if l.kind = Spot then
          power := !power *.
            (0.02 +. one ((-. dot d l.dir /. dist -. rl.cos_out)
                          /. max (rl.cos_in -. rl.cos_out) 1e-6));
        !power /. dist2 *.
          (if round then 1. else one ((dot n d +. !reach) /. dist))
      end
    end in
  if lam > 0 || m.rough > 0.4 || guess <= 0. then guess
  else begin
    let wi = norm d in
    eval_opaque_s m n wo wi;
    let fmax = max eval_scratch.(0)
                 (max eval_scratch.(1) eval_scratch.(2)) in
    guess *. (1. +. 3. *. fmax /. max (dot n wi) 0.05)
  end

(* upstream direct-light picks: deep in fur (lam>1, bounce>0,
   <=4 lights) one random light stands for all (few, many=all);
   of >4, six from camera / one deeper, picked by share with
   evenly spread marks. Returns (index, many, few, picks<all).
   Draws the mark rng exactly when upstream does. *)
let light_picks lights m lam bounce p n wo rng =
  let all = Array.length lights in
  let few = lam > 1 && bounce > 0 && all <= 4 in
  let picks = if all <= 4 then all
              else if bounce = 0 then min all 6 else 1 in
  let sum = ref 0. in
  if picks < all then
    Array.iter (fun rl -> sum := !sum +. light_share rl m lam p n wo)
      lights;
  let mark = if few || picks < all then rng_f rng else 0. in
  let out = ref [] in
  let past = ref 0. and from = ref 0 in
  for i = 0 to picks - 1 do
    let k = ref i and many = ref 1. and skip = ref false in
    if few then begin
      if !k <> int_of_float (mark *. float_of_int all)
      then skip := true
      else many := float_of_int all
    end else if picks < all then begin
      let want = (float_of_int !k +. mark)
                 /. float_of_int picks *. !sum in
      let some = ref 0. in
      while !from < all
            && (some := light_share lights.(!from) m lam p n wo;
                !past +. !some <= want) do
        past := !past +. !some; incr from
      done;
      if !from >= all then skip := true
      else begin
        k := !from;
        many := !sum /. (!some *. float_of_int picks)
      end
    end;
    if not !skip then out := (!k, !many, few, picks < all) :: !out
  done;
  List.rev !out

let sample_light rl p rng =
  if sample_light_s rl p rng then
    Some { wi = v3 ls_scratch.(0) ls_scratch.(1) ls_scratch.(2);
           dist = ls_scratch.(3);
           radiance = v3 ls_scratch.(4) ls_scratch.(5) ls_scratch.(6);
           pdf = ls_scratch.(7) }
  else None

(* upstream hit_light: area rect / sun disk, (t, radiance, solid-angle pdf) *)
let hl_scratch = Array.make 3 0. (* t, pdf, glare; radiance rl.le*glare *)
let hit_light_s rl o d tmax seg_t =
  let l = rl.l in
  match l.kind with
  | Area ->
    let dn = dot d l.dir in
    if dn >= -1e-9 then false
    else
      let t = dot (sub l.pos o) l.dir /. dn in
      if t <= 1e-6 || t >= tmax then false
      else
        let q = sub (add o (mul d t)) l.pos in
        let u = dot q rl.t /. (l.size *. 0.5) in
        let v = dot q rl.b /. (l.size2 *. 0.5) in
        if abs_float u > 1. || abs_float v > 1. then false
        else begin
          hl_scratch.(0) <- t;
          let dt = t +. seg_t in (* upstream hit_light dt *)
          hl_scratch.(1) <- dt *. dt /. (-.dn *. l.size *. l.size2);
          hl_scratch.(2) <- glare l.soft u v;
          true
        end
  | Sun when rl.cos_max < 1. && tmax >= 1e29 ->
    if dot d (neg l.dir) > rl.cos_max then begin
      hl_scratch.(0) <- 1e30;
      hl_scratch.(1) <- 1. /. (2. *. pi *. (1. -. rl.cos_max));
      hl_scratch.(2) <- 1.;
      true
    end else false
  | _ -> false

let hit_light rl o d tmax =
  if hit_light_s rl o d tmax 0.
  then Some (hl_scratch.(0), mul rl.le hl_scratch.(2), hl_scratch.(1)) else None

(* ------------------------------------------------------------------ sky *)

type world = {
  top : v3; horizon : v3; bottom : v3; strength : float;
  glow : v3; glow_height : float;
  physical : float; sun_dir : v3; sun_strength : float;
  fog : float; fog_color : v3; fog_height : float;
  (* upstream World.sweep: studio backdrop centre, z = radius
     (0 = none); World.room: photo studio window direction *)
  sweep : v3; room : v3;
}

let default_world = {
  top = v3 0.2 0.4 0.8; horizon = v3 0.8 0.85 0.9; bottom = v3 0.3 0.28 0.25;
  strength = 1.; glow = zero; glow_height = 0.1;
  physical = 0.; sun_dir = norm (v3 0.4 0.3 0.8); sun_strength = 1.;
  fog = 0.; fog_color = splat 0.8; fog_height = 0.;
  sweep = zero; room = zero;
}

let vexp v = v3 (exp v.x) (exp v.y) (exp v.z)

(* upstream sky_tr *)
let sky_tr w z k =
  let z = max z 0. *. 800. in
  let am = sqrt (z *. z +. 1601.) -. z in
  (* upstream: vexp(((ray + splat(0.023*physical)) * k
     + (0.03,0.035,0.002)) * -am) *)
  vexp (mul (add (mul (add (v3 0.046 0.108 0.265)
                           (splat (0.023 *. w.physical))) k)
                 (v3 0.03 0.035 0.002)) (-.am))


(* upstream sky, incl. the photo-studio room branch *)
let sky w d =
  let z = d.z in
  let glow_k = exp (-.max z 0. /. max w.glow_height 1e-3) in
  let glow = mul w.glow glow_k in
  if w.physical > 0. then begin
    let s = w.sun_dir in
    let cg = dot d s in
    let mie = 0.021 *. w.physical in
    let hg = 1.5776 -. 1.52 *. cg in
    let pm = mie *. 0.0337 /. (hg *. sqrt hg) in
    let ray = v3 0.046 0.108 0.265 in
    let sc = add (mul ray (0.0597 *. (1. +. cg *. cg))) (splat pm) in
    let bt = add ray (splat (mie *. 1.1)) in
    let tv = sky_tr w z 1. in
    let k = 1. -. clamp z 0. 1. in
    let ts = add (sky_tr w s.z (k *. k *. k *. k))
                 (mul (sky_tr w s.z 0.15) 0.2) in
    let c = mul (had (had (v3 (sc.x /. bt.x) (sc.y /. bt.y) (sc.z /. bt.z))
                          (sub (splat 1.) tv)) ts)
                (4. *. w.sun_strength *. w.strength
                 *. smooth_step (-0.12) 0. s.z) in
    add (lerpv c (mul w.bottom (lum c)) (sqrt (max (-.z) 0.))) glow
  end else begin
    (* scalar lanes: lerpv horizon b t = horizon + (b-horizon)*t *)
    let (bx, by, bz, t) =
      if z >= 0. then (w.top.x, w.top.y, w.top.z, z ** 0.6)
      else (w.bottom.x, w.bottom.y, w.bottom.z, (-.z) ** 0.4) in
    let cx = w.horizon.x +. (bx -. w.horizon.x) *. t
    and cy = w.horizon.y +. (by -. w.horizon.y) *. t
    and cz = w.horizon.z +. (bz -. w.horizon.z) *. t in
    let c = v3 (cx *. w.strength +. w.glow.x *. glow_k)
               (cy *. w.strength +. w.glow.y *. glow_k)
               (cz *. w.strength +. w.glow.z *. glow_k) in
    if w.room = zero then c
    else begin
      (* A room with its window toward [room]: light and cool
         there, dark and warm on the far side (upstream). *)
      let t = 0.5 +. 0.5 *. dot d w.room in
      let v = noise_v (add (had d (v3 2.5 2.5 5.)) (splat 7.3)) in
      mul (had c (lerpv (v3 0.12 0.09 0.07) (v3 2.2 2.15 2.1)
                    (t *. t *. t)))
          (0.2 +. 1.6 *. v *. v)
    end
  end

(* upstream murk verbatim: fog optical depth, closed-form
   height falloff. The a >= -700 clamp is load-bearing: with
   fog = 0 (halo's ground-blown-snow term when low = 0), a ray
   heading down over a long t otherwise makes exp(-a) overflow
   to inf and 0 * inf = NaN black samples (no-ground snow/fog
   residual, round 23). *)
let murk fog high o d t =
  if high <= 0. then fog *. t
  else
    let a = max (d.z *. t /. high) (-700.) in
    fog *. t *. exp (-.o.z /. high)
    *. (if abs_float a < 1e-6 then 1.
        else (1. -. exp (-.a)) /. a)

(* ---- weather (upstream render.rt sweep/streaks/wet) ---- *)

(* how high snow blows along the ground, metres (upstream LOW) *)
let low_height = 0.22

(* upstream streaks: how thick what blows by at p is, 1 on average,
   long streaks along the wind *)
let streaks a p =
  let q = sub (mul p a.aunit) (mul a.wind a.atime) in
  let way = norm_in a.wind in
  let on k =
    noise_v (mul (v3 (dot q way *. 0.5)
                      ((q.y *. way.x -. q.x *. way.y) *. 2.2)
                      (q.z *. 3. -. a.atime)) k) in
  let n = on 0.6 +. 0.5 *. on 1.9 in
  n *. n *. n *. 2.

(* upstream sweep: optical depth of ground-blown snow along a ray *)
let sweep a o d t =
  let high = low_height /. a.aunit in
  let t = min t (100. /. a.aunit) in
  let at = if d.z < -1e-6
           then clamp ((high *. 0.7 -. o.z) /. d.z) 0. t else t in
  murk a.low high o d t *. streaks a (add o (mul d at))

(* upstream wet: water darkens/glosses the surface, puddles where
   level with rain rings; returns (material, water normal) *)
let wet a m p n =
  let q = mul p a.aunit in
  let k = a.wet *. smooth_step (-0.2) 0.5 n.z in
  let pool = smooth_step 0.62 0.50
               (fbm (mul q 1.3) 3 +. 0.25 *. (1. -. a.wet))
             *. smooth_step 0.95 0.99 n.z *. k in
  let m = { m with
    base = mul m.base (1. -. 0.45 *. k *. (1. -. m.metallic));
    rough = (m.rough *. (1. -. 0.6 *. k)) *. (1. -. pool)
            +. 0.02 *. pool } in
  if pool <= 0. then (m, n)
  else begin
    (* in each 9cm square one drop after another, at its own place *)
    let q = mul q 11. in
    let x = floor q.x and y = floor q.y in
    let xi = int_of_float x and yi = int_of_float y in
    let age = a.atime *. 2.2 +. hash3 xi yi 0 in
    let drops = floor age in
    let age = age -. drops in
    let di = int_of_float drops in
    let of_ k = hash3 xi yi (di * 2 + k) in
    let v = v3 (q.x -. x -. 0.3 -. 0.4 *. of_ 1)
               (q.y -. y -. 0.3 -. 0.4 *. of_ 2) 0. in
    let r = len v in
    let ring = (r -. age *. 0.45) *. 14. in
    (* upstream round(x).1 is the sine; OCaml: sin ring*2 *)
    let up = 0.25 *. (1. -. age) *. exp (-.ring *. ring)
             *. sin (ring *. 2.) in
    (m, norm_in (lerpv n (add (v3 0. 0. 1.) (mul (norm_in v) up)) pool))
  end

(* ------------------------------------------------------------------ tracer *)

type scene = {
  bvh : bvh; mats : material array; lights : rlight array;
  world : world; bounces : int; clamp_indirect : float;
  ground : (float * int) option; (* z, material index *)
}

(* Upstream render setup, world sun (render.rt): with a
   physical sky the sun light's colour is sun_color *
   sky_tr(world, sun_dir.z, 1) * smooth_step(-0.03, 0.01,
   sun_dir.z) -- the air eats the low sun -- and by_day then
   dims windows emission by that sun. blender_common hands
   the raw sun_color over as a camera-flagged Sun light; the
   attenuation is applied here, on a copy of the lights array
   (the caller's scene is never mutated, so meter + render +
   moments re-derive the same scene; the copy is cached on
   the original array + world identity so the C kernel
   registration is shared). le is recomputed with prep_light's
   formula, t/b/cos_max untouched. *)
let world_sun_cache
  : (rlight array * world * rlight array) option ref = ref None
let apply_world_sun sc =
  let w = sc.world in
  if w.sun_strength <= 0. then begin by_day_den := 1.; sc end
  else
    let idx = ref (-1) in
    Array.iteri (fun i rl ->
      if rl.l.kind = Sun && rl.l.camera then idx := i) sc.lights;
    if !idx < 0 then begin by_day_den := 1.; sc end
    else begin
      let rl = sc.lights.(!idx) in
      let color =
        if w.physical > 0. then
          mul (had rl.l.color (sky_tr w w.sun_dir.z 1.))
            (smooth_step (-0.03) 0.01 w.sun_dir.z)
        else rl.l.color in
      (* upstream by_day denominator; sun.dir = -sun_dir *)
      by_day_den :=
        max (1. -. 8. *. (-.w.sun_dir.z) *. rl.l.power
             *. lum color) 1.;
      if w.physical <= 0. then sc
      else
        let lights =
          match !world_sun_cache with
          | Some (orig, ow, copy)
            when orig == sc.lights && ow == w -> copy
          | _ ->
            let copy = Array.copy sc.lights in
            let le =
              if rl.cos_max < 1. then
                mul color
                  (rl.l.power
                   /. (2. *. pi *. (1. -. rl.cos_max)))
              else zero in
            copy.(!idx) <-
              { rl with l = { rl.l with color }; le };
            world_sun_cache := Some (sc.lights, w, copy);
            copy in
        { sc with lights }
    end

let acc l v indirect clampv =
  let m = max_comp v in
  if indirect && clampv > 0. && m > clampv
  then add l (mul v (clampv /. m)) else add l v

(* acc with scalar v lanes, identical arithmetic *)
let acc3 l vx vy vz indirect clampv =
  let m = max vx (max vy vz) in
  if indirect && clampv > 0. && m > clampv then begin
    let k = clampv /. m in
    v3 (l.x +. vx *. k) (l.y +. vy *. k) (l.z +. vz *. k)
  end else v3 (l.x +. vx) (l.y +. vy) (l.z +. vz)

(* shadow transmittance: upstream shadow() + pass_through() --
   opaque ground blocks outright; transmissive hits pass
   (1-alpha) + tint * tm * (1-Fresnel), depth media absorb
   over the distance from the shadow origin *)
let shadow sc o d tmax =
  let ground_blocks =
    match sc.ground with
    | Some (gz, gm) when abs_float d.z > 1e-12 ->
      let t = (gz -. o.z) /. d.z in
      let m = sc.mats.(gm) in
      t > 1e-7 && t < tmax
      && m.alpha >= 1. && (m.transmission <= 0. || m.metallic >= 1.)
    | _ -> false in
  if ground_blocks then zero else
  (* scalar lanes + direct kernel call: no v3 origin, no hit
     record; identical arithmetic and pass order *)
  let rec go trx try_ trz ox oy oz remaining travelled passes =
    if passes >= 64 || Array.length sc.bvh.kid_code = 0 then
      (trx, try_, trz)
    else begin
      kernel_ray.(0) <- ox; kernel_ray.(1) <- oy;
      kernel_ray.(2) <- oz; kernel_ray.(3) <- d.x;
      kernel_ray.(4) <- d.y; kernel_ray.(5) <- d.z;
      kernel_ray.(6) <- remaining;
      let prim = bvh_intersect sc.bvh.kernel.k kernel_ray kernel_out in
      if prim < 0 then (trx, try_, trz)
      else begin
        let ht = kernel_out.(0) in
        let tri = sc.bvh.tris.(prim) in
        let m = sc.mats.(tri.mat) in
        let alpha = clamp m.alpha 0. 1. in
        let tm = alpha *. clamp m.transmission 0. 1.
                 *. (1. -. clamp m.metallic 0. 1.) in
        let ng = norm (cross tri.e1 tri.e2) in
        let cos_ = dot ng d in
        let front = cos_ < 0. in
        let ior = max m.ior 1.0001 in
        let fr = fresnel_dielectric (abs_float cos_)
                   (if front || m.depth > 0. then ior
                    else 1. /. ior) in
        let tint =
          if m.depth > 0. then
            if front then v3 1. 1. 1.
            else if m.transmission > 0. then begin
              let e = (travelled +. ht) /. m.depth in
              v3 ((max m.base.x 1e-4) ** e)
                 ((max m.base.y 1e-4) ** e)
                 ((max m.base.z 1e-4) ** e)
            end else v3 1. 1. 1.
          else if front then m.base else v3 1. 1. 1. in
        let kt = tm *. (1. -. fr) in
        let px = (1. -. alpha) +. tint.x *. kt
        and py = (1. -. alpha) +. tint.y *. kt
        and pz = (1. -. alpha) +. tint.z *. kt in
        if max px (max py pz) <= 0. then (0., 0., 0.)
        else begin
          let eps = 1e-5 *. (1. +. sqrt (ox *. ox +. oy *. oy
                                         +. oz *. oz)) in
          let step = ht +. eps in
          let remaining = remaining -. ht -. eps in
          if remaining <= 0. then (trx *. px, try_ *. py, trz *. pz)
          else go (trx *. px) (try_ *. py) (trz *. pz)
                 (ox +. d.x *. step) (oy +. d.y *. step)
                 (oz +. d.z *. step) remaining
                 (travelled +. step) (passes + 1)
        end
      end
    end in
  let (trx, try_, trz) = go 1. 1. 1. o.x o.y o.z tmax 0. 0 in
  let tr = ref (v3 trx try_ trz) in
  (* strands: light goes on through, tinted bright(tip)*THROUGH
     per strand met (upstream shadow hair traverse, THROUGH=0.5;
     max<1e-2 blocks outright) *)
  if max_comp !tr > 0. && hair_count () > 0 then
    tr := shadow_hair o d tmax !tr;
  !tr

(* ---- emissive triangles (upstream Ctx emit_* + sample_emitter) ----
   Table of every bvh tri whose material glows, weighted by
   emitted power lum(le)*area, built lazily from the scene handed
   to trace/render and cached on physical identity of
   (bvh, mats, material_extras): a fresh scene rebuilds, forked
   row workers inherit the parent's table. le is the raw material
   emission (extra emissive*emission_strength when set, else
   material.emit, which blender_common already folds strength
   into), exactly upstream's m.emissive*emission_strength.
   ON by default; set_emissive_sampling false restores the old
   path bit for bit (emission weight 1, no NEE sample, no halo
   lamp, no extra RNG draws). *)
let emissive_sampling = ref true
let set_emissive_sampling b = emissive_sampling := b

type emit_table = {
  et_tri : int array; et_le : v3 array; et_ng : v3 array;
  et_lum : float array; et_cdf : float array;
  et_near : int array; et_total : float;
}
let emit_empty = { et_tri = [||]; et_le = [||]; et_ng = [||];
                   et_lum = [||]; et_cdf = [||]; et_near = [||];
                   et_total = 0. }
let emit_cache
  : (bvh * material array * material_extra array * float
     * emit_table) option ref = ref None

let raw_emit sc mi =
  if mi < 0 || mi >= Array.length sc.mats then zero
  else
    let ex = extra_of mi in
    if max_comp ex.emissive > 0.
    then mul ex.emissive (eff_emission_strength ex)
    else sc.mats.(mi).emit

let ensure_emitters sc =
  if not !emissive_sampling then emit_empty
  else
    match !emit_cache with
    | Some (b, m, e, den, t)
      when b == sc.bvh && m == sc.mats && e == !material_extras
           && den = !by_day_den -> t
    | _ ->
      let tris = ref [] and les = ref [] and ngs = ref [] in
      let lums = ref [] and cdfs = ref [] and total = ref 0. in
      for k = 0 to Array.length sc.bvh.tris - 1 do
        let t = sc.bvh.tris.(k) in
        let le = raw_emit sc t.mat in
        if max_comp le > 0. then begin
          let cr = cross t.e1 t.e2 in
          let cl = len cr in
          let ll = lum le in
          let pw = ll *. cl *. 0.5 in
          if pw > 0. then begin
            total := !total +. pw;
            tris := k :: !tris; les := le :: !les;
            ngs := (if cl > 1e-300 then mul cr (1. /. cl)
                    else v3 0. 0. 1.) :: !ngs;
            lums := ll :: !lums; cdfs := !total :: !cdfs
          end
        end
      done;
      let cdf = Array.of_list (List.rev !cdfs) in
      let n = Array.length cdf in
      (* upstream emit_near: where each of n equal parts of the
         total starts in the cdf, for a near-direct pick *)
      let near = Array.make n 0 in
      let k = ref 0 and i = ref 0 in
      while !k < n do
        if !i < n
           && cdf.(!k) *. float_of_int n
              >= float_of_int !i *. !total then begin
          near.(!i) <- !k; incr i
        end else incr k
      done;
      let t = { et_tri = Array.of_list (List.rev !tris);
                et_le = Array.of_list (List.rev !les);
                et_ng = Array.of_list (List.rev !ngs);
                et_lum = Array.of_list (List.rev !lums);
                et_cdf = cdf; et_near = near; et_total = !total } in
      emit_cache :=
        Some (sc.bvh, sc.mats, !material_extras, !by_day_den, t);
      t

let emissive_total sc = (ensure_emitters sc).et_total

(* upstream Ctx::uv sheet triple for a tri hit, when the material
   selects per-corner UVs (tscale<0); fp_uv is travel*pix in
   trace, 0 in sample_emitter (upstream pix arg there is 0) *)
let sheet_extra bvh ex ti hu hv fp_uv =
  if ex.tscale < 0. && ti >= 0 && ti < Array.length !tri_uvs then
    let (a, b, c) = !tri_uvs.(ti) in
    if a.z *. b.z *. c.z > 0. then begin
      let t = bvh.tris.(ti) in
      let pp = sub b a and qq = sub c a in
      let det = pp.x *. qq.y -. qq.x *. pp.y in
      let uu = sub (mul t.e1 qq.y) (mul t.e2 pp.y) in
      let vv = sub (mul t.e2 pp.x) (mul t.e1 qq.x) in
      let o0 = add a (add (mul pp hu) (mul qq hv)) in
      let oz = max (fp_uv *. abs_float det
                    /. max (min (len uu) (len vv)) 1e-30) 1e-9 in
      let sgn = if det > 0. then 1. else if det < 0. then -1. else 0. in
      (* MikkTSpace frame: T orthogonalised against the
         geometric normal, B = w * cross(N, T) with the
         handedness w from the raw bitangent -- the raw
         normalised B is not orthogonal and mirrored UV
         islands sampled black cracks *)
      let ng = norm (cross t.e1 t.e2) in
      let tt = norm (mul uu sgn) in
      let tt = norm (sub tt (mul ng (dot ng tt))) in
      let w = if dot (cross ng tt) (mul vv sgn) < 0. then -1. else 1. in
      { ex with uv = [| { o0 with z = oz };
                        tt; mul (cross ng tt) w |] }
    end else ex
  else ex

(* upstream sample_emitter: pick an emissive triangle by emitted
   power and a uniform point on it: (wi, dist, le, solid-angle
   pdf). Front side only. Non-plain materials (photo map,
   windows, lit pattern) have their emission evaluated at the
   point, fp=1e3 as upstream; the pdf still uses raw lum. *)
let sample_emitter sc p rng =
  let et = ensure_emitters sc in
  if et.et_total <= 0. then None
  else begin
    let u = rng_f rng *. et.et_total in
    let n = Array.length et.et_cdf in
    let lo = ref et.et_near.(min (int_of_float
                                    (u /. et.et_total
                                     *. float_of_int n)) (n - 1)) in
    while !lo > 0 && et.et_cdf.(!lo - 1) >= u do decr lo done;
    while !lo + 1 < n && et.et_cdf.(!lo) < u do incr lo done;
    let k = et.et_tri.(!lo) in
    let t = sc.bvh.tris.(k) in
    let le = et.et_le.(!lo) in
    let r1 = sqrt (rng_f rng) in
    let r2 = rng_f rng in
    let bu = r1 *. (1. -. r2) and bv = r1 *. r2 in
    let q = add (add t.p0 (mul t.e1 bu)) (mul t.e2 bv) in
    let ng = et.et_ng.(!lo) in
    let dv = sub q p in
    let dist2 = len2 dv in
    if dist2 < 1e-12 then None
    else
      let dist = sqrt dist2 in
      let wi = mul dv (1. /. dist) in
      let cos_l = -.dot ng wi in
      if cos_l <= 1e-6 then None
      else
        let pdf = et.et_lum.(!lo) *. dist2 /. (et.et_total *. cos_l) in
        let mi = t.mat in
        let ex = extra_of mi in
        let ti0 = if Array.length ex.ti > 0 then ex.ti.(0) else 0 in
        let plain = ti0 = 0
                    && (ex.shader = 0
                        || (ex.shader <> sh_windows && ex.lit <= 0.)) in
        let le = if plain then le
                 else (let (mm, _, _, _) = material_at sc.mats.(mi)
                              (sheet_extra sc.bvh ex k bu bv 0.)
                              t k q ng wi 1e3 bu bv in mm).emit in
        Some (wi, dist *. (1. -. 1e-5), le, pdf)
  end

(* upstream halo: light the fog along a ray sends back to its
   start, one point per light, more likely nearer the light
   (Kulla & Fajardo 2012) so lamps have halos and things in
   front cut beams out. Things that glow count as one extra
   lamp, at a point picked for this ray by sample_emitter
   (upstream halo's last iteration; None ends the loop). *)
let halo sc o d tmax rng =
  let wd = sc.world and a = !air_ref in
  let l = ref zero in
  let end_ = min tmax (6. /. wd.fog) in
  let n = Array.length sc.lights in
  let extra = if emissive_total sc > 0. then 1 else 0 in
  let i = ref 0 and stop = ref false in
  while !i < n + extra && not !stop do
    let lamp =
      if !i < n then sc.lights.(!i)
      else match sample_emitter sc o rng with
        | None -> stop := true;
          { l = mk_light Point o zero zero 0.; t = zero; b = zero;
            cos_out = 0.; cos_in = 0.; cos_max = 0.; le = zero }
        | Some (wi, r, le, pdf) ->
          { l = mk_light Point (add o (mul wi r)) zero le
                  (4. *. pi *. r *. r /. max pdf 1e-9);
            t = zero; b = zero; cos_out = 0.; cos_in = 0.;
            cos_max = 0.; le = zero } in
    incr i;
    if not !stop then begin
    let v = sub lamp.l.pos o in
    let mid = dot v d in
    let h = max (sqrt (abs_float (len2 v -. mid *. mid)))
              (0.02 /. a.aunit) in
    let a0 = atan (-.mid /. h) and a1 = atan ((end_ -. mid) /. h) in
    let u = rng_f rng in
    let y = h *. tan (a0 +. (a1 -. a0) *. u *. u) in
    let (t, w) = if lamp.l.kind = Sun then (end_ *. u, end_)
                 else (mid +. y,
                       2. *. u *. (a1 -. a0) *. (h *. h +. y *. y) /. h) in
    let p = add o (mul d t) in
    match sample_light lamp p rng with
    | None -> ()
    | Some s ->
      (* it drifts by in banks, which the wind takes along *)
      let q = sub (mul p a.aunit) (mul a.wind a.atime) in
      let k = wd.fog
              *. (if wd.fog_height > 0.
                  then exp (-.p.z /. wd.fog_height) else 1.)
              *. (0.4 +. 1.2 *. noise_v (had q (v3 0.7 0.7 1.2))) in
      let k = if a.low > 0.
              then k +. 2.5 *. a.low
                        *. exp (-.p.z *. a.aunit /. low_height)
                        *. streaks a p
              else k in
      let k = k *. w
              *. exp (-.murk wd.fog wd.fog_height o d t
                      -. murk a.low (low_height /. a.aunit) o d t)
              *. ahead (dot s.wi d) 0.5 in
      l := add !l (had (mul s.radiance k) (shadow sc p s.wi s.dist))
    end
  done;
  !l

(* upstream trace core: returns radiance. *)
(* denoiser guide buffers for the current sample *)
let guide_want = ref false
let guide_albedo = ref zero
let guide_normal = ref zero
let guide_fur = ref false (* camera ray met fur (upstream Sum.furry) *)
(* upstream FLAKE stack slot: Some t = the next trace's first hit
   is a flake/drop at distance t (lam=3, mi=-2 below), bounce
   limit min(bounces,1) — light on a flake need not come far *)
let flake_pending : float option ref = ref None
(* upstream trace far: depth of first thing met (1e30 = miss),
   for strew depth-testing flakes against each sample *)
let trace_far = ref (-1.)
(* upstream ctx.clamp override while shading flakes (0.4/exp) *)
let clamp_override : float option ref = ref None


(* ---- C trace kernel (src/trace_kernel.c) ----
   Whole opaque path in C+AVX2 for eligible scenes: no hair/flake/
   photo. windows/ripple/lit/wet/fog/halo/env/hair, finish/wear/
   rough_var, SSS, transmission, emissive are ported (named
   presets set
   fin=2/3, so excluding them sent every preset-material scene
   down the OCaml path). Same spp/bounces/RNG stream/draw
   order and float arithmetic as trace_ocaml below, so output is
   pixel-identical; anything ineligible (or no AVX2, or
   BOB_TRACE_KERNEL=0) keeps the OCaml path. Build wiring: add
   trace_kernel.c next to bvh_kernel.c/denoise_kernel.c in
   build.sh (cp line and both ocamlopt lines, before -cclib -lm). *)
external trace_caps : unit -> int = "caml_trace_caps"
external trace_register : float array -> int array -> float array -> int
  = "caml_trace_register"
external trace_release : int -> unit = "caml_trace_release"
external trace_batch : int -> float array -> float array ->
  int array -> int array -> Bytes.t -> bool
  = "caml_trace_batch_bc" "caml_trace_batch"
(* two-pass batch: ints [w h spp seed moment pass some], counts =
   extra samples per pixel (full image, pass 2), data = raw14 rows
   (prefilled with first-pass sums in pass 2) *)
external trace_batch_ex : int -> float array -> float array ->
  int array -> int array -> int array -> bool
  = "caml_trace_batch_ex_bc" "caml_trace_batch_ex"
external trace_spots_init : float -> unit = "caml_trace_spots_init"
external trace_spots_use : int -> int = "caml_trace_spots_use"
external trace_spots_clear : unit -> unit = "caml_trace_spots_clear"
external trace_set_exp : float -> unit = "caml_trace_set_exp"
external trace_one : int -> float array -> int array -> bool
  = "caml_trace_one"
external trace_meter : int -> float array -> int array ->
  float array -> bool = "caml_trace_meter"
external trace_assemble :
  float array -> int array -> float array -> float array ->
  float array -> float array -> float array -> float array ->
  int -> float array -> unit
  = "caml_trace_assemble_bc" "caml_trace_assemble"
external trace_tonemap : float array -> Bytes.t -> Bytes.t ->
  float array -> int array -> unit = "caml_trace_tonemap"
external trace_strew : float array -> Bytes.t -> float array ->
  int array -> unit = "caml_trace_strew"
external trace_drift : int -> float array -> int array ->
  float array -> int = "caml_trace_drift"
type trace_kernel_handle = { tk : int }
let trace_kernel_cache
  : (bvh * material array * rlight array * world
     * material_extra array * (float * int) option * int * float
     * air_full * env_image option * (hair_seg array * float array)
     * float array * (v3 * v3 * v3) array * trace_kernel_handle)
    option ref = ref None
let trace_kernel_eligible sc =
  trace_caps () land 1 <> 0
  && (match sc.ground with
      | None -> true
      | Some (_, mi) -> mi >= 0 && mi < Array.length sc.mats)
  && Array.for_all (fun t ->
       t.mat >= 0 && t.mat < Array.length sc.mats) sc.bvh.tris
  && (let ok = ref true in
      for mi = 0 to Array.length sc.mats - 1 do
        let ex = extra_of mi in
        (* rest records (material_at frame transform) and pend
           split branches are C-side since round 19 integration,
           so neither refuses eligibility any more; photo/UV
           sheet (ti) still does. *)
        if ex.shader < 0 || ex.shader > 12
           || Array.exists (fun i -> i <> 0) ex.ti
        then ok := false
      done; !ok)
let trace_kernel_register sc =
  let ntri = Array.length sc.bvh.tris in
  let nw = Array.length sc.bvh.kid_code / 8 in
  let nmat = Array.length sc.mats in
  let nlight = Array.length sc.lights in
  let env_n = match !env_ref with
    | Some e -> Array.length e.ecdf | None -> 0 in
  let nhair = hair_count () in
  (* hair travels as its own array (round17): blitting 32
     doubles/seg into the blob cost a zero-fill + copy of the
     whole hair section per registration.  The blob itself is
     create_float: every slot the C kernel reads is written
     below or derived C-side (pad slots m14/15, tri22/23 are
     never read; ex22..34 are C-derived; ex47 = dirt fx.z). *)
  let total_base = ntri * 24 + ntri * 9 + nw * 48 + nmat * 16
              + nmat * 48 + nlight * 32 + 30 + 16
              + env_n * 4 + 2 + ntri * 9 in
  (* Rest-record transport (round 19 integration, C side
     landed): the extended blob appends, after the tri_edges
     section, rest corners ntri*9 (a,b,c per tri, parallel to
     bvh.tris, zero triple = no record, exactly tri_rest) then
     per-material rest flags nmat (1. = extra.rest).
     caml_trace_register accepts the base or extended size;
     tk_trace's material site evaluates material_at's frame
     transform when the flag and record are present (ground
     and emitter-sample sites stay unrested, as here). Packed
     only when some material is rest, so other scenes keep
     the base blob. *)
  let rest_transport =
    let any = ref false in
    for mi = 0 to nmat - 1 do
      if (extra_of mi).rest then any := true
    done; !any in
  (* Edge extension (round 20): after the rest extension (or
     the base blob), per-material edge tint nmat*3 from
     material_extra.edge; always packed (zeros = Schlick /
     C-side preset-signature shim). Aniso extension (round
     21): after edge, per-material (aniso, brush) nmat*2.
     caml_trace_register accepts every prefix combination. *)
  let total = (if rest_transport
               then total_base + ntri * 9 + nmat else total_base)
              + nmat * 3 + nmat * 2 in
  let blob = Array.create_float total in
  let put3 off v =
    blob.(off) <- v.x; blob.(off+1) <- v.y; blob.(off+2) <- v.z in
  Array.iteri (fun i t ->
    let b = i * 24 in
    put3 b t.p0; put3 (b+3) t.e1; put3 (b+6) t.e2;
    put3 (b+9) t.n0; put3 (b+12) t.n1; put3 (b+15) t.n2;
    blob.(b+18) <- float_of_int t.mat) sc.bvh.tris;
  let off = ref (ntri * 24) in
  Array.blit sc.bvh.tri_flat 0 blob !off (ntri * 9);
  off := !off + ntri * 9;
  Array.blit sc.bvh.box_flat 0 blob !off (nw * 48);
  off := !off + nw * 48;
  Array.iteri (fun i m ->
    let b = !off + i * 16 in
    put3 b m.base;
    blob.(b+3) <- m.metallic; blob.(b+4) <- m.rough;
    blob.(b+5) <- m.transmission; blob.(b+6) <- m.ior;
    blob.(b+7) <- m.clearcoat; blob.(b+8) <- m.sheen;
    put3 (b+9) m.emit;
    blob.(b+12) <- m.alpha; blob.(b+13) <- m.depth) sc.mats;
  off := !off + nmat * 16;
  for mi = 0 to nmat - 1 do
    let ex = extra_of mi and b = !off + mi * 48 in
    blob.(b) <- float_of_int ex.shader;
    put3 (b+1) ex.color2;
    blob.(b+4) <- ex.shader_scale; blob.(b+5) <- ex.bump;
    put3 (b+6) ex.center;
    blob.(b+9) <- ex.half_height; blob.(b+10) <- ex.snow;
    blob.(b+11) <- ex.lit;
    put3 (b+12) ex.grain_x; put3 (b+15) ex.grain_up;
    put3 (b+18) ex.emissive;
    blob.(b+21) <- eff_emission_strength ex;
    (* slots 22..34 are C-side pad (grain axes/planks/head_on);
       35..38 carry finish/wear/rough_var for eval_pattern *)
    blob.(b+35) <- float_of_int ex.fin;
    blob.(b+36) <- ex.fin_k;
    blob.(b+37) <- ex.wear;
    blob.(b+38) <- ex.rough_var;
    blob.(b+39) <- ex.sss;
    put3 (b+40) ex.sss_color;
    put3 (b+43) ex.sss_radius;
    blob.(b+46) <- ex.round_fx;
    (* slot 47 = dirt fx.z (round 18): C trace must apply, after
       blur and the n.ng fix, when dirt>0 && bounce<2:
       r=clamp(half_height(slot9)*0.5,0.005,0.2), two RNG draws
       u1,u2 in order, occlusion ray from p+ng*eps along
       cosine_sample(n,u1,u2) to nearest mesh/hair/ground hit
       t<r (ground contact rule as intersect_scene); on hit
       k=min(dirt*2*(1-t/r),1), base=lerp(base,base*(0.3,0.26,0.2),k),
       rough+=(1-rough)*k; guide albedo/mirror read after dirt.
       Strand hits read their part's extra (hair flat slot 23 =
       hmat). C side landed round 18 (tk_dirt_t in
       trace_kernel.c, C grow fills slot 23). *)
    blob.(b+47) <- ex.dirt
  done;
  off := !off + nmat * 48;
  Array.iteri (fun i rl ->
    let l = rl.l and b = !off + i * 32 in
    blob.(b) <- float_of_int
      (match l.kind with Sun -> 0 | Area -> 1 | Point -> 2 | Spot -> 3);
    put3 (b+1) l.pos; put3 (b+4) l.dir; put3 (b+7) l.color;
    blob.(b+10) <- l.power; blob.(b+11) <- l.radius;
    blob.(b+12) <- l.size; blob.(b+13) <- l.size2;
    blob.(b+14) <- l.angle; blob.(b+15) <- l.blend;
    (* slot 16 packs camera + 2*soft (29..31 are C-derived) *)
    blob.(b+16) <- (if l.camera then 1. else 0.)
                   +. 2. *. float_of_int l.soft;
    put3 (b+17) rl.t; put3 (b+20) rl.b;
    blob.(b+23) <- rl.cos_out; blob.(b+24) <- rl.cos_in;
    blob.(b+25) <- rl.cos_max;
    put3 (b+26) rl.le) sc.lights;
  off := !off + nlight * 32;
  let w = sc.world and b = !off in
  put3 b w.top; put3 (b+3) w.horizon; put3 (b+6) w.bottom;
  blob.(b+9) <- w.strength;
  put3 (b+10) w.glow;
  blob.(b+13) <- w.glow_height; blob.(b+14) <- w.physical;
  put3 (b+15) w.sun_dir;
  blob.(b+18) <- w.sun_strength; blob.(b+19) <- w.fog;
  put3 (b+20) w.fog_color;
  blob.(b+23) <- w.fog_height;
  put3 (b+24) w.sweep; put3 (b+27) w.room;
  blob.(b+30) <- sc.clamp_indirect;
  blob.(b+31) <- (match sc.ground with Some (gz, _) -> gz | None -> 0.);
  (* air params 32..45: wet low lit atime aunit wind3 rain much
     size gust fps *)
  let a = !air_ref in
  blob.(b+32) <- a.wet; blob.(b+33) <- a.low;
  blob.(b+34) <- (if a.lit then 1. else 0.);
  blob.(b+35) <- a.atime; blob.(b+36) <- a.aunit;
  put3 (b+37) a.wind;
  blob.(b+40) <- (if a.rain then 1. else 0.);
  blob.(b+41) <- a.much; blob.(b+42) <- a.size;
  blob.(b+43) <- a.gust; blob.(b+44) <- a.fps;
  (* env section: px3 + cdf per pixel, strength, rot *)
  (match !env_ref with
   | Some e ->
     for i = 0 to env_n - 1 do
       put3 (b + 46 + i * 3) e.epx.(i)
     done;
     Array.blit e.ecdf 0 blob (b + 46 + env_n * 3) env_n;
     blob.(b + 46 + env_n * 4) <- e.estrength;
     blob.(b + 47 + env_n * 4) <- e.erot
   | None ->
     blob.(b + 46) <- 0.; blob.(b + 47) <- 0.);
  (* hair: 32 doubles/seg hp0 haxis hlen hradius hradius2
     hcolor hcolor2 hdark hrough hway0 hway1 pad, passed as
     its own array -- the C-grown flat array goes straight
     through, records are packed once here *)
  let hair_arr =
    if Array.length !hair_flat > 0 then !hair_flat
    else begin
      let ha = Array.create_float (nhair * 32) in
      let put3' off v =
        ha.(off) <- v.x; ha.(off+1) <- v.y; ha.(off+2) <- v.z in
      Array.iteri (fun i sg ->
        let hb = i * 32 in
        put3' hb sg.hp0; put3' (hb+3) sg.haxis;
        ha.(hb+6) <- sg.hlen; ha.(hb+7) <- sg.hradius;
        ha.(hb+8) <- sg.hradius2;
        put3' (hb+9) sg.hcolor; put3' (hb+12) sg.hcolor2;
        ha.(hb+15) <- (if sg.hdark then 1. else 0.);
        ha.(hb+16) <- sg.hrough;
        put3' (hb+17) sg.hway0; put3' (hb+20) sg.hway1;
        ha.(hb+23) <- float_of_int sg.hmat;
        ha.(hb+28) <- 0.; ha.(hb+29) <- 0.;
        ha.(hb+30) <- 0.; ha.(hb+31) <- 0.) !hair_segs;
      ha
    end in
  (* rounded-edge neighbour normals after the env slots;
     absent edges read as zero normals C-side *)
  if Array.length !tri_edges >= ntri * 9 then
    Array.blit !tri_edges 0 blob (b + 48 + env_n * 4)
      (ntri * 9)
  else
    Array.fill blob (b + 48 + env_n * 4) (ntri * 9) 0.;
  (* rest extension (layout above): corners then flags *)
  if rest_transport then begin
    let rb = total_base in
    for i = 0 to ntri - 1 do
      let (a, bb, c) =
        if i < Array.length !tri_rest then !tri_rest.(i)
        else (zero, zero, zero) in
      put3 (rb + i * 9) a; put3 (rb + i * 9 + 3) bb;
      put3 (rb + i * 9 + 6) c
    done;
    for mi = 0 to nmat - 1 do
      blob.(rb + ntri * 9 + mi) <-
        (if (extra_of mi).rest then 1. else 0.)
    done
  end;
  (* edge + aniso extensions (layout above) *)
  let eb = total - nmat * 3 - nmat * 2 in
  for mi = 0 to nmat - 1 do
    put3 (eb + mi * 3) (extra_of mi).edge
  done;
  let ab = total - nmat * 2 in
  for mi = 0 to nmat - 1 do
    let ex = extra_of mi in
    blob.(ab + mi * 2) <- ex.aniso;
    blob.(ab + mi * 2 + 1) <- float_of_int ex.brush
  done;
  let meta = Array.make (6 + nw * 16 + ntri + 3) 0 in
  meta.(0) <- ntri; meta.(1) <- nw; meta.(2) <- nmat;
  meta.(3) <- nlight; meta.(4) <- sc.bounces;
  meta.(5) <- (match sc.ground with Some (_, mi) -> mi | None -> -1);
  Array.blit sc.bvh.kid_code 0 meta 6 (nw * 8);
  Array.blit sc.bvh.kid_count 0 meta (6 + nw * 8) (nw * 8);
  Array.blit sc.bvh.order 0 meta (6 + nw * 16) ntri;
  (match !env_ref with
   | Some e -> meta.(6 + nw * 16 + ntri) <- e.ew;
               meta.(7 + nw * 16 + ntri) <- e.eh
   | None -> ());
  meta.(8 + nw * 16 + ntri) <- nhair;
  let h = { tk = trace_register blob meta hair_arr } in
  Gc.finalise (fun h -> trace_release h.tk) h;
  h
let trace_kernel_handle sc =
  if not (trace_kernel_eligible sc) then None
  else match !trace_kernel_cache with
    | Some (b, m, li, w, e, g, bo, cl, a, ev, hs, te, tr, h)
      when b == sc.bvh && m == sc.mats && li == sc.lights
           && w == sc.world && e == !material_extras
           && g = sc.ground && bo = sc.bounces
           && cl = sc.clamp_indirect && a = !air_ref
           && ev == !env_ref && fst hs == !hair_segs
           && snd hs == !hair_flat
           && te == !tri_edges && tr == !tri_rest -> Some h
    | _ ->
      let h = trace_kernel_register sc in
      trace_kernel_cache :=
        Some (sc.bvh, sc.mats, sc.lights, sc.world,
              !material_extras, sc.ground, sc.bounces,
              sc.clamp_indirect, !air_ref, !env_ref,
              (!hair_segs, !hair_flat), !tri_edges, !tri_rest, h);
      Some h
let trace_io = Array.make 21 0.
let trace_rng_io = Array.make 23 0

(* C trace_one with caller-owned io arrays (thread-safe: the C
   stub releases the runtime lock around tk_trace and the scene
   is read-only). io keeps guide/far outputs for the caller. *)
let trace_c h o0 d0 rng io rio guide clampv flakev pix =
  io.(0) <- o0.x; io.(1) <- o0.y; io.(2) <- o0.z;
  io.(3) <- d0.x; io.(4) <- d0.y; io.(5) <- d0.z;
  io.(6) <- pix;
  io.(7) <- (if guide then 1. else 0.);
  io.(19) <- clampv;
  io.(20) <- flakev;
  let u32 x =
    let f = Int32.to_int x in
    if f < 0 then f + 4294967296 else f in
  let chunk v i =
    Int64.to_int (Int64.logand
                    (Int64.shift_right_logical v (32 * i))
                    0xFFFFFFFFL) in
  rio.(0) <- chunk rng.state 0;
  rio.(1) <- chunk rng.state 1;
  rio.(2) <- chunk rng.inc 0;
  rio.(3) <- chunk rng.inc 1;
  rio.(4) <- u32 rng.key;
  rio.(5) <- u32 rng.idx;
  rio.(6) <- rng.dim;
  for i = 0 to 15 do rio.(7 + i) <- u32 rng.now.(i) done;
  if trace_one h.tk io rio then begin
    let unchunk a b =
      Int64.logor (Int64.of_int a)
                  (Int64.shift_left (Int64.of_int b) 32) in
    rng.state <- unchunk rio.(0) rio.(1);
    rng.dim <- rio.(6);
    for i = 0 to 15 do
      rng.now.(i) <- Int32.of_int rio.(7 + i)
    done;
    Some (v3 io.(8) io.(9) io.(10))
  end else None

(* SSS spatial residual (round 18 probe meanabs 0.115) was
   not the walk: mat("skin", color=..., subsurface=1, ...)
   -- upstream preset() has no skin and look() runs only
   without color=, so fin stays put and no finish noise;
   blender_common set fin=finish_kind for every named mat.
   Fixed round 19 integration in blender_common
   apply_material: preset/look known threaded out,
   fin = if known then finish_kind else p.fin (wear kwarg
   still forces 1), skin sss slot gated on look having run
   (named, not has_color, metal <= 0). SSS probe and
   skin0/plain/plastic byte-identical to oracle. *)
(* upstream walk(): random-walk SSS, Chiang et al. albedo inversion.
   Returns exit point, outward normal, path weight. *)
let sss_walk sc ex alb p ng n wo ior rng =
  let co k =
    let a = clamp (if k = 0 then alb.x else if k = 1 then alb.y else alb.z)
              0. 0.999 in
    let r = if k = 0 then ex.sss_radius.x
            else if k = 1 then ex.sss_radius.y else ex.sss_radius.z in
    let t = 1. /. max r 1e-7 in
    (t, t *. (1. -. exp (a *. (-5.09406 +. a *. (2.61188 -. a *. 4.31805))))) in
  let (c0, c1, c2) = (co 0, co 1, co 2) in
  let sig_t = v3 (fst c0) (fst c1) (fst c2) in
  let sig_s = v3 (snd c0) (snd c1) (snd c2) in
  let axis v k = if k = 0 then v.x else if k = 1 then v.y else v.z in
  let w = ref (mul (v3 (1. /. (0.8 +. 0.2 *. clamp alb.x 0. 1.))
                        (1. /. (0.8 +. 0.2 *. clamp alb.y 0. 1.))
                        (1. /. (0.8 +. 0.2 *. clamp alb.z 0. 1.)))
                 (1. -. fresnel_dielectric (dot n wo) ior)) in
  let du = rng_f rng in
  let dv = rng_f rng /. (ior *. ior) in
  let d = ref (cosine_sample (neg ng) du dv) in
  let o = ref (sub p (mul ng (1e-5 *. (1. +. len p)))) in
  let res = ref None and i = ref 0 in
  while !i < 256 && !res = None do
    incr i;
    let k = min (int_of_float (rng_f rng *. 3.)) 2 in
    let t = -.log (1. -. rng_f rng) /. axis sig_t k in
    let hit = intersect sc.bvh !o !d t in
    (* upstream walk uses intersect_scene: hair nearer than mesh
       wins, then ground plane with its contact rule *)
    let best = match hit with Some h -> h.t | None -> t in
    let hair_hit = intersect_hair !o !d best in
    let (best, front) =
      match hair_hit, hit with
      | Some (ht, _, _, _), _ -> (ht, false)
      | None, Some h ->
        let tri = sc.bvh.tris.(h.tri) in
        (h.t, dot (norm (cross tri.e1 tri.e2)) !d < 0.)
      | None, None -> (t, false) in
    let ground_hit =
      match sc.ground with
      | Some (gz, _) when abs_float !d.z > 1e-12 ->
        let gt = (gz -. !o.z) /. !d.z in
        if gt > 1e-7
           && gt < best *. (if front then 1. -. 1e-7
                            else 1. +. 1e-7)
        then Some gt else None
      | _ -> None in
    let th = match ground_hit with
      | Some gt -> gt
      | None -> if hair_hit <> None || hit <> None then best else t in
    let tr = vexp (mul sig_t (-.th)) in
    match ground_hit, hair_hit, hit with
    | Some gt, _, _ ->
      let nn = if !d.z < 0. then v3 0. 0. 1. else v3 0. 0. (-1.) in
      res := Some (add !o (mul !d gt), neg nn, neg nn,
                   mul (had !w tr) (3. /. (tr.x +. tr.y +. tr.z)))
    | None, Some (ht, hi, hu, _), _ ->
      let seg = !hair_segs.(hi) in
      let xp = add seg.hp0 (mul seg.haxis (hu *. seg.hlen)) in
      let hng = norm (lerpv seg.hway0 seg.hway1 hu) in
      let hn = norm (sub (mul hng (dot hng !d)) !d) in
      ignore ht;
      res := Some (xp, neg hng, neg hn,
                   mul (had !w tr) (3. /. (tr.x +. tr.y +. tr.z)))
    | None, None, Some h ->
      let tri = sc.bvh.tris.(h.tri) in
      let ng0 = norm (cross tri.e1 tri.e2) in
      let ng_out = if dot ng0 !d > 0. then ng0 else neg ng0 in
      (* upstream exit shading normal s.n.neg(): interpolated
         vertex normal oriented outward (s.n faces the walk ray) *)
      let w0 = 1. -. h.u -. h.v in
      let xn0 = norm (v3 (tri.n0.x *. w0 +. tri.n1.x *. h.u
                          +. tri.n2.x *. h.v)
                         (tri.n0.y *. w0 +. tri.n1.y *. h.u
                          +. tri.n2.y *. h.v)
                         (tri.n0.z *. w0 +. tri.n1.z *. h.u
                          +. tri.n2.z *. h.v)) in
      let xn0 = round_normal tri h.tri h.u h.v xn0 !d in
      let xn = if dot xn0 ng_out < 0. then neg xn0 else xn0 in
      (* upstream silhouette tilt on s.n, negated for exit *)
      let cv = dot xn !d in
      let xn = if cv < 0.02
               then norm (add xn (mul !d (0.02 -. cv))) else xn in
      res := Some (add !o (mul !d h.t), ng_out, xn,
                   mul (had !w tr) (3. /. (tr.x +. tr.y +. tr.z)))
    | None, None, None ->
      let pd = had sig_t tr in
      w := mul (had !w (had sig_s tr))
             (3. /. (pd.x +. pd.y +. pd.z +. 1e-300));
      o := add !o (mul !d t);
      let z = 1. -. 2. *. rng_f rng in
      let r = sqrt (max (1. -. z *. z) 0.) in
      let phi = 2. *. pi *. rng_f rng in
      d := v3 (r *. cos phi) (r *. sin phi) z
  done;
  !res

(* upstream intersect_scene reduced to its distance, for the
   dirt occlusion ray: nearest mesh/hair hit within [r], then
   the ground contact rule (a front-facing hit hides the ground
   a hair sooner). None = nothing hemmed in. *)
let dirt_occlusion_t sc o d r =
  let best = ref r and on_front = ref false and hit = ref false in
  (match intersect sc.bvh o d r with
   | Some h ->
     let t = sc.bvh.tris.(h.tri) in
     best := h.t; hit := true;
     on_front := dot (cross t.e1 t.e2) d < 0.
   | None -> ());
  (match intersect_hair o d !best with
   | Some (t, _, _, _) ->
     best := t; hit := true; on_front := false
   | None -> ());
  (match sc.ground with
   | Some (gz, _) when abs_float d.z > 1e-12 ->
     let t = (gz -. o.z) /. d.z in
     if t > 1e-7
        && t < !best *. (if !hit && !on_front then 1. -. 1e-7
                         else 1. +. 1e-7)
     then begin best := t; hit := true end
   | _ -> ());
  if !hit then Some !best else None

let trace_ocaml sc o0 d0 rng =
  let clampv = match !clamp_override with
    | Some c -> c | None -> sc.clamp_indirect in
  (* upstream most: a flake's light need not have come far;
     each strand/flake hit grows it by one (round 20) *)
  let most = ref (if !flake_pending <> None
                  then min sc.bounces 1 else sc.bounces) in
  let strand_asp = ref 1. in
  trace_far := -1.;
  let l = ref zero in
  let beta = ref (splat 1.) in
  let prev_pdf = ref 0. in
  let after_opaque = ref false in
  let blur = ref 0. in
  let o = ref o0 and d = ref d0 in
  let bounce = ref 0 in
  let travel = ref 0. in
  (* upstream seg_t: distance since the last opaque vertex,
     alpha passes included, for emission MIS pdf *)
  let seg_t = ref 0. in
  let et = ensure_emitters sc in
  (* upstream sig: absorption medium the ray is inside
     (colour, 1/depth), set on refracting in, cleared out *)
  let sig_c = ref zero and sig_k = ref 0. in
  let guide_open = ref true in (* first non-mirror hit sets coat *)
  let guide_tint = ref (splat 1.) in
  let guide_tint_opaque m =
    if !guide_open then begin
      let hd = head_on m.ior in
      guide_tint := had !guide_tint
        (v3 (hd +. (m.base.x -. hd) *. m.metallic)
            (hd +. (m.base.y -. hd) *. m.metallic)
            (hd +. (m.base.z -. hd) *. m.metallic))
    end in
  guide_fur := false;
  guide_albedo := zero; guide_normal := zero;
  let prev_fur = ref false in (* last accepted hit was a strand *)
  let alive = ref true in
  (* upstream pend[4]/np/splits: branches split off at smooth
     dielectric surfaces along the camera's specular chain,
     traced after the current one ends (LIFO). C side landed
     round 19 integration (trace_kernel.c tk_trace, same
     state and split test/weights); eligibility refusal
     removed. *)
  let pend = Array.make 4 (zero, zero, zero, zero, 0., 0) in
  (* upstream stored light: spot this path tells of *)
  let note = ref None in
  let np = ref 0 and splits = ref 0 in
  let passes = ref 0 in
  while !alive || !np > 0 do
    if not !alive then begin
      decr np;
      let (po, pd, pb, psc, psk, pbo) = pend.(!np) in
      o := po; d := pd; beta := pb;
      sig_c := psc; sig_k := psk; bounce := pbo;
      prev_fur := false; prev_pdf := 0.; after_opaque := false;
      blur := 0.; guide_open := false; alive := true;
      passes := 0; seg_t := 0.
    end;
    (* ground plane *)
    let ground_hit =
      match sc.ground with
      | Some (gz, mi) when abs_float !d.z > 1e-12 ->
        let t = (gz -. !o.z) /. !d.z in
        if t > 1e-9 then Some (t, mi) else None
      | _ -> None in
    (* direct kernel call: no hit record/option allocation *)
    let prim =
      if Array.length sc.bvh.kid_code = 0 then -1
      else begin
        kernel_ray.(0) <- !o.x; kernel_ray.(1) <- !o.y;
        kernel_ray.(2) <- !o.z; kernel_ray.(3) <- !d.x;
        kernel_ray.(4) <- !d.y; kernel_ray.(5) <- !d.z;
        kernel_ray.(6) <- 1e30;
        bvh_intersect sc.bvh.kernel.k kernel_ray kernel_out
      end in
    let (th, surf) =
      match prim with
      | _ when prim >= 0 ->
        let ht = kernel_out.(0) and hu = kernel_out.(1)
        and hv = kernel_out.(2) in
        let t = sc.bvh.tris.(prim) in
        let p = v3 (!o.x +. !d.x *. ht) (!o.y +. !d.y *. ht)
                   (!o.z +. !d.z *. ht) in
        (* ng0 = norm (cross e1 e2), scalar lanes *)
        let cx = t.e1.y *. t.e2.z -. t.e1.z *. t.e2.y
        and cy = t.e1.z *. t.e2.x -. t.e1.x *. t.e2.z
        and cz = t.e1.x *. t.e2.y -. t.e1.y *. t.e2.x in
        let cl = sqrt (cx *. cx +. cy *. cy +. cz *. cz) in
        let (ngx, ngy, ngz) =
          if cl <= 1e-300 then (0., 0., 1.)
          else let il = 1. /. cl in (cx *. il, cy *. il, cz *. il) in
        let front = ngx *. !d.x +. ngy *. !d.y +. ngz *. !d.z < 0. in
        let ng = if front then v3 ngx ngy ngz
                 else v3 (-.ngx) (-.ngy) (-.ngz) in
        let w0 = 1. -. hu -. hv in
        let nx = t.n0.x *. w0 +. t.n1.x *. hu +. t.n2.x *. hv
        and ny = t.n0.y *. w0 +. t.n1.y *. hu +. t.n2.y *. hv
        and nz = t.n0.z *. w0 +. t.n1.z *. hu +. t.n2.z *. hv in
        let nl = sqrt (nx *. nx +. ny *. ny +. nz *. nz) in
        let n0 = if nl <= 1e-300 then v3 0. 0. 1.
                 else let il = 1. /. nl in
                      v3 (nx *. il) (ny *. il) (nz *. il) in
        let n = round_normal t prim hu hv n0 !d in
        let n = if dot n ng < 0. then neg n else n in
        let cv = -. dot n !d in
        let n = if cv < 0.02
                then norm (sub n (mul !d (0.02 -. cv))) else n in
        (ht, Some (p, n, ng, front, t.mat, None, Some (prim, hu, hv)))
      | _ -> (1e30, None) in
    (* hair strands, nearer than mesh wins (upstream) *)
    let (th, surf) =
      match intersect_hair !o !d th with
      | Some (t, hi, u, hh) ->
        let seg = !hair_segs.(hi) in
        let p = add seg.hp0 (mul seg.haxis (u *. seg.hlen)) in
        let ng = norm (lerpv seg.hway0 seg.hway1 u) in
        let n = norm (sub (mul ng (dot ng !d)) !d) in
        (t, Some (p, n, ng, false, -1, Some (seg, hh, u), None))
      | None -> (th, surf) in
    (* upstream ground contact rule (see trace_kernel.c) *)
    let (th, surf) =
      match ground_hit with
      | Some (gt, mi) when gt > 1e-7
          && gt < th *. (match surf with
                         | Some (_, _, _, true, _, _, _) ->
                           1. -. 1e-7
                         | _ -> 1. +. 1e-7) ->
        let up = !d.z < 0. in
        let nn = v3 0. 0. (if up then 1. else -1.) in
        (gt, Some (add !o (mul !d gt), nn, nn, up, mi, None, None))
      | _ -> (th, surf) in
    (* upstream intersect_scene FLAKE: first hit is the flake *)
    let (th, surf) =
      match !flake_pending with
      | Some ft when !bounce = 0 ->
        flake_pending := None;
        (ft, Some (add !o (mul !d ft), neg !d, neg !d, false, -2,
                   None, None))
      | _ -> (th, surf) in
    (match surf with Some _ -> travel := !travel +. th
     | None -> ()); (* upstream: miss adds 0 *)
    if !sig_k > 0. then begin
      let e = !sig_k *. th in
      beta := had !beta
                (v3 (!sig_c.x ** e) (!sig_c.y ** e)
                    (!sig_c.z ** e))
    end;
    (* fog, ground-blown snow and lit-fog halo (upstream) *)
    let wd = sc.world in
    if wd.fog > 0. then begin
      let a = !air_ref in
      let od = murk wd.fog wd.fog_height !o !d (min th 1e6) in
      let od = if a.low > 0. then od +. sweep a !o !d th else od in
      let tr = exp (-.od) in
      if a.lit && !bounce = 0 then
        l := add !l (had !beta (halo sc !o !d th rng));
      let fc = if wd.physical > 0. || a.lit
               then sky wd (norm (v3 !d.x !d.y (max !d.z 0.03)))
               else mul wd.fog_color wd.strength in
      l := add !l (had !beta (mul fc (1. -. tr)));
      beta := mul !beta tr;
      if tr < 1e-4 then alive := false
    end;
    if !alive then begin
      (* upstream studio sweep backdrop: a soft glow behind the
         part on the ground plane, falling off to the horizon.
         The part is lit by the lamps: it sees less of the
         backdrop than the camera does (blur > 0 halves k). *)
      (match surf, sc.ground with
       | Some (p, _, _, _, mi, _, _), Some (_, gmi)
         when wd.sweep.z > 0. && mi = gmi ->
         let px = p.x -. wd.sweep.x and py = p.y -. wd.sweep.y in
         let r = sqrt (px *. px +. py *. py) /. wd.sweep.z in
         let k = smooth_step 0.5 3.25 r in
         let far = smooth_step 2.5 12. r in
         let glow = if wd.room = zero
                    then lerpv (splat 0.55) wd.horizon far
                    else sky wd (norm (v3 px py 0.)) in
         let k2 = if !blur > 0. then 0.5 *. k else k in
         l := add !l (mul (had !beta glow) (k2 *. wd.strength));
         beta := mul !beta (1. -. k)
       | _ -> ());
      (* area/sun lights hit by ray, MIS *)
      for li_ = 0 to Array.length sc.lights - 1 do
        let rl = sc.lights.(li_) in
        if (rl.l.kind = Area || rl.l.kind = Sun)
           && (!bounce > 0 || rl.l.camera)
           && not (!prev_pdf = 0. && !after_opaque) then
          if hit_light_s rl !o !d th !seg_t then begin
            let w = if !prev_pdf > 0.
                    then power_heuristic !prev_pdf hl_scratch.(1)
                    else 1. in
            l := acc3 !l (!beta.x *. rl.le.x *. hl_scratch.(2) *. w)
                         (!beta.y *. rl.le.y *. hl_scratch.(2) *. w)
                         (!beta.z *. rl.le.z *. hl_scratch.(2) *. w)
                      (!bounce >= 2) clampv
          end done;
      match surf with
      | None ->
        (* upstream counted: env seen through glass after an
           opaque vertex was counted by its shadow ray *)
        let counted = !prev_pdf = 0. && !after_opaque in
        let sk = match !env_ref with
          | Some e ->
            let at = env_pix e !d in
            if counted then zero
            else
              let w = if !prev_pdf > 0.
                      then power_heuristic !prev_pdf
                             (env_pdf e !d at)
                      else 1. in
              mul (env_le e at) w
          | None -> mul (sky wd !d)
                      (if wd.sweep.z > 0. && !blur > 0.
                       then 0.5 else 1.) in
        l := acc3 !l (!beta.x *. sk.x) (!beta.y *. sk.y)
                     (!beta.z *. sk.z) (!bounce >= 2) clampv;
        if !guide_open then begin
          guide_albedo := had !guide_tint
            (match !env_ref with
             | Some e -> env_le e (env_pix e !d)
             | None -> sk);
          guide_normal := neg !d;
          guide_open := false
        end;
        if !bounce = 0 then trace_far := 1e30;
        alive := false
      | Some (p, n, ng, front, mi, hair, hit_uv) ->
        (* mi=-2: flake/drop (upstream Ctx::hair flying, lam=3):
           lamps glint on its many faces, base 2.5 (1 with HDRI),
           rough = HG forward share rain 0.85 / snow 0.45 *)
        let raw0 = if mi >= 0 then sc.mats.(mi)
                   else if mi = -2 then
                     { default_material with
                       base = splat (if !env_ref = None then 2.5 else 1.);
                       rough = if !air_ref.rain then 0.85 else 0.45;
                       ior = 1.55 }
                   else { default_material with
                          (* upstream 1.3.2: strands have no
                             alpha cutout (s.on >= STRAND) *)
                          alpha = 1.;
                          base = (match hair with
                                  | Some (seg, _, u) ->
                                    let c = lerpv seg.hcolor
                                              seg.hcolor2 u in
                                    if seg.hdark then bright c else c
                                  | None -> splat 0.8);
                          rough = (match hair with
                                   | Some (seg, _, _) -> seg.hrough
                                   | None -> 0.5) } in
        let ex = extra_of mi in
        (* upstream Ctx::uv: sheet triple from tri corners when
           tscale<0; footprint arg is travel*pix, not the blurred fp *)
        let ex = match hit_uv with
          | Some (ti_, hu, hv) ->
            sheet_extra sc.bvh ex ti_ hu hv
              (!travel *. !pix_angle)
          | None -> ex in
        (* upstream fp = travel*pix*(1+300*blur) *)
        let fp = !travel *. !pix_angle *. (1. +. 300. *. !blur) in
        let (raw, n, hit_asp, hit_bt) =
          if hair = None && mi <> -2 then
            (match hit_uv with
             | Some (ti_, hu, hv) ->
               material_at raw0 ex sc.bvh.tris.(ti_)
                 ti_ p n !d fp hu hv
             | None ->
               eval_pattern_fp raw0 ex p n !d fp)
          else (raw0, n, 1., zero) in
        (* upstream wet: only plain surfaces (lam=0) *)
        let (raw, n) = if !air_ref.wet > 0. && hair = None && mi >= 0
                       then wet !air_ref raw p n else (raw, n) in
        let eps = 1e-5 *. (1. +. len p) in
        let alpha = clamp raw.alpha 0. 1. in
        if alpha < 1. && (alpha <= 0. || rng_f rng >= alpha) then begin
          (* upstream alpha pass cap (C kernel has it too) *)
          if !passes >= 64 then alive := false
          else begin
            incr passes;
            seg_t := !seg_t +. th +. eps;
            o := add p (mul !d eps) (* pass through, not a bounce *)
          end
        end else begin
          if !bounce = 0 && !trace_far < 0. then trace_far := !travel;
          (* upstream fur/most (round 20): strand/flake hit
             grows the bounce budget and marks fur; any other
             accepted hit clears it. asp reads the old fur. *)
          strand_asp := (if !prev_fur then 0. else 1.);
          if hair <> None || mi = -2 then begin
            incr most; prev_fur := true
          end else prev_fur := false;
          current_edge :=
            (if mi >= 0 then
               if max_comp ex.edge > 0. then ex.edge
               else preset_edge_of_raw raw0
             else zero);
          current_asp := hit_asp; current_bt := hit_bt;
          let m = ref raw in
          if !blur > 0. && raw.transmission <= 0. then
            (* upstream path regularisation: rough and (lam<2)
               cc_a widen by blur; strand cc_a is the hit
               offset, flake lam=3 -- neither widens *)
            m := { raw with rough = max raw.rough !blur;
                   cc_a = (if hair = None && mi <> -2
                           then max raw.cc_a (!blur *. !blur)
                           else raw.cc_a) };
          (* upstream: a shading normal turned away from the
             geometric one falls back to it *)
          let n = if dot n ng < 0. then
                    (match surf with
                     | Some (_, sn, _, _, _, _, _) -> sn
                     | None -> n)
                  else n in
          (* upstream dirt fx.z (render.rt:2525): dirt settles
             where the surface is hemmed in -- one short cosine
             occlusion ray (half the part's half-height, 5mm to
             20cm) darkens toward (0.3,0.26,0.2)*base and dulls
             crevices and corners, bounces 0..1 only. The two
             RNG draws happen whenever dirt>0, hit or miss.
             Strand hits read their part's dirt (hmat). *)
          let dirt =
            if mi >= 0 then ex.dirt
            else match hair with
              | Some (seg, _, _) -> (extra_of seg.hmat).dirt
              | None -> 0. in
          if dirt > 0. && !bounce < 2 then begin
            let hh = if mi >= 0 then ex.half_height
                     else match hair with
                       | Some (seg, _, _) ->
                         (extra_of seg.hmat).half_height
                       | None -> 1. in
            let r = clamp (hh *. 0.5) 0.005 0.2 in
            let u1 = rng_f rng in
            let u2 = rng_f rng in
            match dirt_occlusion_t sc (add p (mul ng eps))
                    (cosine_sample n u1 u2) r with
            | Some t ->
              let k = min (dirt *. 2. *. (1. -. t /. r)) 1. in
              m := { !m with
                     base = lerpv !m.base
                              (had !m.base (v3 0.3 0.26 0.2)) k;
                     rough = !m.rough +. (1. -. !m.rough) *. k }
            | None -> ()
          end;
          (* upstream coat: guide closes at first non-mirror hit
             (or bounce>=3, mirror read after dirt); furry
             counts those samples *)
          if !guide_open then begin
            let mirror = (!m.transmission > 0.5
                          || !m.metallic > 0.5
                          || max_comp !m.base < 0.03)
                         && !m.rough < 0.15 in
            if not mirror || !bounce >= 3 then begin
              guide_albedo := had !guide_tint !m.base;
              guide_normal := n;
              guide_fur := hair <> None || mi = -2;
              guide_open := false
            end
          end;
          (* emission, front only, MIS-weighted against
             emissive-triangle sampling (upstream): lpdf is the
             solid-angle pdf sample_emitter would have given
             this hit, from raw lum and seg_t+th *)
          if max_comp raw.emit > 0. && front
             && not (!prev_pdf = 0. && !after_opaque) then begin
            let w = if !prev_pdf > 0. && et.et_total > 0. then
                      let dt = !seg_t +. th in
                      let lpdf = lum (raw_emit sc mi) *. dt *. dt
                                 /. (et.et_total
                                     *. max (-.dot ng !d) 1e-9) in
                      power_heuristic !prev_pdf lpdf
                    else 1. in
            l := acc !l (mul (had !beta raw.emit) w)
                   (!bounce >= 2) clampv
          end;
          if !bounce >= !most then alive := false
          else begin
            passes := 0;
            seg_t := 0.;
            let wo = v3 (-. !d.x) (-. !d.y) (-. !d.z) in
            (match hair with
             | None when mi = -2 ->
               guide_tint_opaque !m;
               (* flake/drop (upstream strand lam>2): HG phase eval
                  for direct lights/env, HG/isotropic mixture sample,
                  tint 1, prev_pdf=0 (lights passed by after it).
                  back=-2 upstream: no hemisphere rejection. *)
               blur := 0.6;
               let po = add p (mul ng eps) in
               let feval wi = mul !m.base
                                (ahead (-.dot wi wo) !m.rough) in
               List.iter (fun (li_, many, few, subset) ->
                 let rl = sc.lights.(li_) in
                 match sample_light rl p rng with
                 | None -> ()
                 | Some ls ->
                   let f = feval ls.wi in
                   if max_comp f > 0. then begin
                     let v0 = mul (had (had !beta f) ls.radiance)
                                (if few then many else 1.) in
                     let more = worth (mul v0
                                         (if few then 1. else many))
                                  !bounce true rng in
                     if more > 0. then begin
                     let tr = shadow sc po ls.wi ls.dist in
                     if max_comp tr > 0. then begin
                       let v = mul (had v0 tr) more in
                       l := if subset
                            then add !l (mul (acc zero v
                                                (!bounce >= 1) clampv)
                                              many)
                            else acc !l v (!bounce >= 1) clampv
                     end
                     end
                   end)
                 (light_picks sc.lights raw 3 !bounce p n wo rng);
               (match !env_ref with
                | Some e ->
                  let wi = env_sample e rng in
                  let f = feval wi in
                  if max_comp f > 0. then begin
                    let at = env_pix e wi in
                    let epdf = env_pdf e wi at in
                    let v0 = if epdf > 0.
                             then mul (had (had !beta f)
                                         (env_le e at))
                                    (1. /. epdf)
                             else zero in
                    let more = worth v0 !bounce true rng in
                    if more > 0. then begin
                    let tr = shadow sc po wi 1e30 in
                    if max_comp tr > 0. then
                      l := acc !l (mul (had v0 tr) more)
                             (!bounce >= 1) clampv
                    end
                  end
                | None -> ());
               (* one emissive-triangle sample (upstream lam>1:
                  f as eval, pdf_opaque = 0, weight 1/lpdf) *)
               if et.et_total > 0. then begin
                 match sample_emitter sc p rng with
                 | None -> ()
                 | Some (wi, dist, le, lpdf) ->
                   let f = feval wi in
                   if max_comp f > 0. then begin
                     let v0 = mul (had (had !beta f) le)
                                (1. /. lpdf) in
                     let more = worth v0 !bounce true rng in
                     if more > 0. then begin
                     let tr = shadow sc po wi dist in
                     if max_comp tr > 0. then
                       l := acc !l (mul (had v0 tr) more)
                              (!bounce >= 1) clampv
                     end
                   end
               end;
               let _r = rng_f rng in (* generic sample r draw *)
               let u = rng_f rng in let v = rng_f rng in
               let turn = 2. *. pi *. rng_f rng in
               let hg = 0.8 in
               let c = if u < !m.rough then
                         let s = (1. -. hg *. hg)
                                 /. (1. -. hg +. 2. *. hg *. v) in
                         (1. +. hg *. hg -. s *. s) /. (2. *. hg)
                       else 2. *. v -. 1. in
               let (t, b) = onb wo in
               let r = sqrt (max (1. -. c *. c) 0.) in
               let wi = sub (add (mul t (r *. cos turn))
                                 (mul b (r *. sin turn)))
                            (mul wo c) in
               prev_pdf := 0.; after_opaque := true;
               o := po; d := wi;
               incr bounce;
               if !bounce > 3 then begin
                 let q = clamp (max_comp !beta) 0.05 0.95 in
                 if rng_f rng > q then alive := false
                 else beta := mul !beta (1. /. q)
               end;
               let bm = max_comp !beta in
               if bm > 20. then beta := mul !beta (20. /. bm)
             | Some (seg, hh, _) ->
               guide_tint_opaque !m;
               (* strand along ng (upstream bt = way); asp = through
                  share, 0 when the previous hit was a strand too.
                  Direct lights by strand eval, then sample it;
                  prev_pdf=0 so lights/env after it are not double counted *)
               let asp = !strand_asp in
               let po = add p (mul ng eps) in
               List.iter (fun (li_, many, few, subset) ->
                 let rl = sc.lights.(li_) in
                 match sample_light rl p rng with
                 | None -> ()
                 | Some ls ->
                   let (f, _) = strand !m.base !m.rough ng hh
                                  asp wo ls.wi None in
                   if max_comp f > 0. then begin
                     let v0 = mul (had (had !beta f) ls.radiance)
                                (if few then many else 1.) in
                     let more = worth (mul v0
                                         (if few then 1. else many))
                                  !bounce true rng in
                     if more > 0. then begin
                     let tr = shadow sc po ls.wi ls.dist in
                     if max_comp tr > 0. then begin
                       let v = mul (had v0 tr) more in
                       l := if subset
                            then add !l (mul (acc zero v
                                                (!bounce >= 1) clampv)
                                              many)
                            else acc !l v (!bounce >= 1) clampv
                     end
                     end
                   end)
                 (light_picks sc.lights raw 2 !bounce p ng wo rng);
               (match !env_ref with
                | Some e ->
                  let wi = env_sample e rng in
                  let (f, _) = strand !m.base !m.rough ng hh
                                 asp wo wi None in
                  if max_comp f > 0. then begin
                    let at = env_pix e wi in
                    let epdf = env_pdf e wi at in
                    let v0 = if epdf > 0.
                             then mul (had (had !beta f)
                                         (env_le e at))
                                    (1. /. epdf)
                             else zero in
                    let more = worth v0 !bounce true rng in
                    if more > 0. then begin
                    let tr = shadow sc po wi 1e30 in
                    if max_comp tr > 0. then
                      l := acc !l (mul (had v0 tr) more)
                             (!bounce >= 1) clampv
                    end
                  end
                | None -> ());
               (* one emissive-triangle sample (upstream lam>1:
                  f as eval, pdf_opaque = 0, weight 1/lpdf) *)
               if et.et_total > 0. then begin
                 match sample_emitter sc p rng with
                 | None -> ()
                 | Some (wi, dist, le, lpdf) ->
                   let (f, _) = strand !m.base !m.rough ng hh
                                  asp wo wi None in
                   if max_comp f > 0. then begin
                     let v0 = mul (had (had !beta f) le)
                                (1. /. lpdf) in
                     let more = worth v0 !bounce true rng in
                     if more > 0. then begin
                     let tr = shadow sc po wi dist in
                     if max_comp tr > 0. then
                       l := acc !l (mul (had v0 tr) more)
                              (!bounce >= 1) clampv
                     end
                   end
               end;
               let _r = rng_f rng in (* generic sample r draw *)
               blur := 0.6;
               let (tint, wi) = strand !m.base !m.rough ng hh
                                  asp wo wo (Some rng) in
               beta := had !beta tint;
               prev_pdf := 0.; after_opaque := true;
               o := po; d := wi;
               incr bounce;
               if !bounce > 3 then begin
                 let q = clamp (max_comp !beta) 0.05 0.95 in
                 if rng_f rng > q then alive := false
                 else beta := mul !beta (1. /. q)
               end;
               let bm = max_comp !beta in
               if bm > 20. then beta := mul !beta (20. /. bm)
             | None ->
            if !m.transmission > 0.
               && rng_f rng < !m.transmission
                              *. (1. -. !m.metallic) then begin
              (* rough dielectric, upstream microfacet refract/reflect;
                 rough/base are the dirtied m (blur never widens a
                 transmissive hit, so m = raw without dirt) *)
              let a = !m.rough *. !m.rough in
              let smooth = !m.rough <= 0.03 in
              let eta = if front then !m.ior
                        else 1. /. !m.ior in
              let h = ref (if smooth then n
                           else let u1 = rng_f rng in
                                ggx_sample_vndf_n n wo a a
                                  u1 (rng_f rng)) in
              let cos_i = ref (dot wo !h) in
              (* upstream pend split: seen straight from the
                 camera through smooth glass, trace reflection
                 and refraction both, each Fresnel-weighted;
                 the reflection branch waits in pend, this path
                 refracts. No RNG draws beyond the transmission
                 draw above (micro_n is n when smooth). *)
              let split_done = ref false in
              if not !after_opaque && !m.rough <= 0.03
                 && !splits < 3 && !np < 4 then begin
                let f = fresnel_dielectric (max !cos_i 0.) eta in
                if f > 0. && f < 1. then begin
                  let rd = norm (sub (mul !h (2. *. !cos_i)) wo) in
                  let k = 1. /. eta in
                  let c2 = 1. -. k *. k *. (1. -. !cos_i *. !cos_i) in
                  if dot rd ng > 0. && c2 >= 0. then begin
                    let td = norm (add (mul (neg wo) k)
                                       (mul !h (k *. !cos_i
                                                -. sqrt c2))) in
                    if dot td ng < 0. then begin
                      pend.(!np) <- (add p (mul rd eps), rd,
                                     mul !beta f, !sig_c, !sig_k,
                                     !bounce + 1);
                      incr np; incr splits;
                      beta := mul !beta ((1. -. f) /. (eta *. eta));
                      if front && not (raw0.depth > 0.
                                       && raw0.transmission > 0.)
                      then beta := had !beta !m.base;
                      if front then
                        guide_tint := had !guide_tint !m.base;
                      if front && raw0.depth > 0.
                         && raw0.transmission > 0. then begin
                        sig_c := vmax raw0.base (splat 1e-4);
                        sig_k := 1. /. raw0.depth
                      end else begin sig_c := zero; sig_k := 0. end;
                      d := td;
                      o := add p (mul !d eps);
                      prev_pdf := 0.;
                      incr bounce;
                      split_done := true
                    end
                  end
                end
              end;
              if not !split_done then begin
              let refl = ref false and nd = ref !d and ok = ref false in
              let tries = ref 0 in
              while !tries < 8 && not !ok do
                incr tries;
                let k = 1. /. eta in
                let c2 = 1. -. k *. k *. (1. -. !cos_i *. !cos_i) in
                refl := c2 < 0.
                        || rng_f rng < fresnel_dielectric (max !cos_i 0.) eta;
                nd := if !refl
                      then norm (sub (mul !h (2. *. !cos_i)) wo)
                      else norm (add (mul (neg wo) k)
                                     (mul !h (k *. !cos_i
                                              -. sqrt (max c2 0.))));
                if !refl = (dot !nd ng > 0.)
                   && (smooth
                       || rng_f rng < smith_g1 (abs_float (dot !nd n)) a)
                then ok := true
                else begin
                  h := (if smooth then n
                        else let u1 = rng_f rng in
                             ggx_sample_vndf_n n wo a a
                               u1 (rng_f rng));
                  cos_i := dot wo !h
                end
              done;
              if !refl <> (dot !nd ng > 0.) then alive := false
              else begin
                if not !refl then begin
                  beta := mul !beta (1. /. (eta *. eta));
                  if front && raw0.depth <= 0. then
                    beta := had !beta !m.base;
                  if front then
                    guide_tint := had !guide_tint !m.base;
                  if front then begin
                    if raw0.depth > 0. && raw0.transmission > 0.
                    then begin
                      sig_c := vmax raw0.base (splat 1e-4);
                      sig_k := 1. /. raw0.depth
                    end else begin sig_c := zero; sig_k := 0. end
                  end else begin sig_c := zero; sig_k := 0. end
                end;
                d := !nd;
                o := add p (mul !d eps);
                prev_pdf := 0.;
                incr bounce
              end
              end (* not split_done *)
            end else begin
              guide_tint_opaque !m;
              let sss_done = ref false in
              (* upstream gate: sss_radius.max > travel*pix*4 *)
              if ex.sss > 0. && front
                 && max_comp ex.sss_radius
                    > !travel *. !pix_angle *. 4. then begin
                let sw = clamp ex.sss 0. 1. *. clamp !m.sss_w 0. 1.
                       *. (1. -. !m.metallic) in
                if rng_f rng < 0.5 *. sw then begin
                  sss_done := true;
                  let alb = if max_comp ex.sss_color > 0.
                            then ex.sss_color else !m.base in
                  match sss_walk sc ex alb p ng n wo !m.ior rng with
                  | None -> alive := false
                  | Some (xp, xng, xn, wgt) ->
                    beta := mul (had !beta wgt) 2.;
                    (* exit as plain Lambert (upstream lam=1: unit
                       albedo -- the walk weight already carries
                       alb via the Chiang inversion) *)
                    let po = add xp (mul xng (1e-5 *. (1. +. len xp))) in
                    List.iter (fun (li_, many, _few, subset) ->
                      let rl = sc.lights.(li_) in
                      match sample_light rl xp rng with
                      | None -> ()
                      | Some ls ->
                        let nl = dot xn ls.wi in
                        if nl > 0. && dot ls.wi xng > 0. then begin
                          let v0 = mul (had !beta ls.radiance)
                                     (nl /. pi) in
                          let more = worth (mul v0 many)
                                       !bounce false rng in
                          if more > 0. then begin
                          let tr = shadow sc po ls.wi ls.dist in
                          if max_comp tr > 0. then begin
                            let v = mul (had v0 tr)
                                      (more
                                       *. (if ls.pdf > 0.
                                           then power_heuristic ls.pdf
                                                  (nl /. pi)
                                           else 1.)) in
                            l := if subset
                                 then add !l (mul (acc zero v
                                                     (!bounce >= 1) clampv)
                                                   many)
                                 else acc !l v (!bounce >= 1) clampv
                          end
                          end
                        end)
                      (light_picks sc.lights !m 1 !bounce xp xn xn rng);
                    (match !env_ref with
                     | Some e ->
                       let wi = env_sample e rng in
                       let nl = dot xn wi in
                       if nl > 0. && dot wi xng > 0. then begin
                         let at = env_pix e wi in
                         let epdf = env_pdf e wi at in
                         let v0 = if epdf > 0.
                                  then mul (had !beta (env_le e at))
                                         (nl /. pi /. epdf)
                                  else zero in
                         let more = worth v0 !bounce false rng in
                         if more > 0. then begin
                         let tr = shadow sc po wi 1e30 in
                         if max_comp tr > 0. then
                           l := acc !l (mul (had v0 tr)
                                          (more
                                           *. power_heuristic epdf
                                                (nl /. pi)))
                                  (!bounce >= 1) clampv
                         end
                       end
                     | None -> ());
                    (* one emissive-triangle sample (upstream
                       lam=1 vertex: f = nl/pi, pdf nl/pi) *)
                    if et.et_total > 0. then begin
                      match sample_emitter sc xp rng with
                      | None -> ()
                      | Some (wi, dist, le, lpdf) ->
                        let nl = dot xn wi in
                        if nl > 0. && dot wi xng > 0. then begin
                          let v0 = mul (had !beta le)
                                     (nl /. pi /. lpdf) in
                          let more = worth v0 !bounce false rng in
                          if more > 0. then begin
                          let tr = shadow sc po wi dist in
                          if max_comp tr > 0. then
                            l := acc !l
                                   (mul (had v0 tr)
                                      (more
                                       *. power_heuristic lpdf
                                            (nl /. pi)))
                                   (!bounce >= 1) clampv
                          end
                        end
                    end;
                    (* upstream generic BSDF sample at lam=1 vertex:
                       lobe draw r, blur, sng hemisphere, RR, clamp *)
                    let _r = rng_f rng in
                    blur := 0.6;
                    let cu = rng_f rng in
                    let cv = rng_f rng in
                    let wi = cosine_sample xn cu cv in
                    if dot wi xng <= 0. then alive := false
                    else begin
                      prev_pdf := dot xn wi /. pi;
                      after_opaque := true;
                      o := po; d := wi; incr bounce;
                      if !bounce > 3 then begin
                        let q = clamp (max_comp !beta) 0.05 0.95 in
                        if rng_f rng > q then alive := false
                        else beta := mul !beta (1. /. q)
                      end;
                      let bm = max_comp !beta in
                      if bm > 20. then beta := mul !beta (20. /. bm)
                    end
                end else begin
                  m := { !m with base = mul !m.base (1. -. sw) };
                  beta := mul !beta (1. /. (1. -. 0.5 *. sw))
                end
              end;
              if not !sss_done then begin
              (* upstream 1.3.2 stored light: widely scattered
                 light ends where the first pass knows it *)
              let spot_done = ref false in
              if !blur > 0. && th > !trace_far *. 0.15
                 && Array.length !spot_words > 0 then begin
                let at = spot_at p ng th in
                let by = had !beta
                           (add !m.base (splat 0.04)) in
                if !spot_known = 0 then begin
                  if !bounce = 1 && !np = 0 then
                    note := Some (at, !l, by)
                end else
                  match spot_light at with
                  | Some v ->
                    l := add !l (had by v);
                    spot_done := true; alive := false; np := 0
                  | None -> ()
              end;
              if not !spot_done then begin
              (* direct lighting NEE + MIS (scalar lanes/scratch) *)
              lobe_probs_s !m (dot n wo);
              let pd = lobe_scratch.(0) and ps = lobe_scratch.(1)
              and pc = lobe_scratch.(2) in
              let po = v3 (p.x +. ng.x *. eps) (p.y +. ng.y *. eps)
                          (p.z +. ng.z *. eps) in
              List.iter (fun (li_, many, _few, subset) ->
                let rl = sc.lights.(li_) in
                if sample_light_s rl p rng then begin
                  let wi = v3 ls_scratch.(0) ls_scratch.(1)
                              ls_scratch.(2) in
                  if dot wi ng > 0. then begin
                    eval_opaque_s !m n wo wi;
                    let fx = eval_scratch.(0) and fy = eval_scratch.(1)
                    and fz = eval_scratch.(2) in
                    if max fx (max fy fz) > 0. then begin
                      let v0 = v3 ((!beta.x *. fx) *. ls_scratch.(4))
                                  ((!beta.y *. fy) *. ls_scratch.(5))
                                  ((!beta.z *. fz) *. ls_scratch.(6)) in
                      let more = worth (mul v0 many)
                                   !bounce false rng in
                      if more > 0. then begin
                      let tr = shadow sc po wi ls_scratch.(3) in
                      if max_comp tr > 0. then begin
                        let w = more
                                *. (if ls_scratch.(7) > 0.
                                    then power_heuristic ls_scratch.(7)
                                           (pdf_opaque_s !m n wo wi pd ps pc)
                                    else 1.) in
                        let vx = (v0.x *. tr.x *. w)
                        and vy = (v0.y *. tr.y *. w)
                        and vz = (v0.z *. tr.z *. w) in
                        l := if subset
                             then add !l (mul (acc3 zero vx vy vz
                                                 (!bounce >= 1) clampv)
                                               many)
                             else acc3 !l vx vy vz (!bounce >= 1) clampv
                      end
                      end
                    end
                  end
                end)
                (light_picks sc.lights !m 0 !bounce p n wo rng);
              (* one env sample, MIS (upstream) *)
              (match !env_ref with
               | Some e ->
                 let wi = env_sample e rng in
                 if dot wi ng > 0. then begin
                   eval_opaque_s !m n wo wi;
                   let fx = eval_scratch.(0) and fy = eval_scratch.(1)
                   and fz = eval_scratch.(2) in
                   if max fx (max fy fz) > 0. then begin
                     let at = env_pix e wi in
                     let epdf = env_pdf e wi at in
                     let le = env_le e at in
                     let v0 = if epdf > 0.
                              then v3 (((!beta.x *. fx) *. le.x)
                                       /. epdf)
                                      (((!beta.y *. fy) *. le.y)
                                       /. epdf)
                                      (((!beta.z *. fz) *. le.z)
                                       /. epdf)
                              else zero in
                     let more = worth v0 !bounce false rng in
                     if more > 0. then begin
                     let tr = shadow sc po wi 1e30 in
                     if max_comp tr > 0. then begin
                       let w = more
                               *. power_heuristic epdf
                                    (pdf_opaque_s !m n wo wi pd ps pc) in
                       l := acc3 !l
                              (v0.x *. tr.x *. w)
                              (v0.y *. tr.y *. w)
                              (v0.z *. tr.z *. w)
                              (!bounce >= 1) clampv
                     end
                     end
                   end
                 end
               | None -> ());
              (* one sample of the emissive triangles, chosen by
                 power, MIS against BSDF sampling (upstream) *)
              if et.et_total > 0. then begin
                match sample_emitter sc p rng with
                | None -> ()
                | Some (wi, dist, le, lpdf) ->
                  if dot wi ng > 0. then begin
                    eval_opaque_s !m n wo wi;
                    let fx = eval_scratch.(0) and fy = eval_scratch.(1)
                    and fz = eval_scratch.(2) in
                    if max fx (max fy fz) > 0. then begin
                      let v0 = v3 (((!beta.x *. fx) *. le.x)
                                   /. lpdf)
                                  (((!beta.y *. fy) *. le.y)
                                   /. lpdf)
                                  (((!beta.z *. fz) *. le.z)
                                   /. lpdf) in
                      let more = worth v0 !bounce false rng in
                      if more > 0. then begin
                      let tr = shadow sc po wi dist in
                      if max_comp tr > 0. then begin
                        let w = more
                                *. power_heuristic lpdf
                                     (pdf_opaque_s !m n wo wi pd ps pc) in
                        l := acc3 !l
                               (v0.x *. tr.x *. w)
                               (v0.y *. tr.y *. w)
                               (v0.z *. tr.z *. w)
                               (!bounce >= 1) clampv
                      end
                      end
                    end
                  end
              end;
              (* sample BSDF *)
              let r = rng_f rng in
              let wi =
                if r < pd then begin
                  blur := 0.6;
                  let u1 = rng_f rng in
                  cosine_sample n u1 (rng_f rng)
                end else
                  let a = !m.rough *. !m.rough in
                  let u1 = rng_f rng in
                  let h =
                    if r >= pd +. ps then
                      ggx_sample_vndf_n n wo !m.cc_a !m.cc_a
                        u1 (rng_f rng)
                    else if !current_asp < 1. then
                      (* upstream: brush frame, ax=a/asp
                         clamped, ay=a*asp *)
                      ggx_sample_vndf n
                        (brush_frame n !current_bt) wo
                        (min (a /. !current_asp) 1.)
                        (a *. !current_asp) u1 (rng_f rng)
                    else
                      ggx_sample_vndf_n n wo a a
                        u1 (rng_f rng) in
                  norm (sub (mul h (2. *. dot wo h)) wo) in
              if dot wi ng <= 0. then alive := false
              else begin
                eval_opaque_s !m n wo wi;
                let pdf = pdf_opaque_s !m n wo wi pd ps pc in
                if pdf <= 1e-12 then alive := false
                else begin
                  let ipdf = 1. /. pdf in
                  beta := v3 (!beta.x *. (eval_scratch.(0) *. ipdf))
                             (!beta.y *. (eval_scratch.(1) *. ipdf))
                             (!beta.z *. (eval_scratch.(2) *. ipdf));
                  prev_pdf := pdf;
                  after_opaque := true;
                  o := po; d := wi;
                  incr bounce;
                  if !bounce > 3 then begin
                    let q = clamp (max_comp !beta) 0.05 0.95 in
                    if rng_f rng > q then alive := false
                    else beta := mul !beta (1. /. q)
                  end;
                  let bm = max_comp !beta in
                  if bm > 20. then beta := mul !beta (20. /. bm)
                end
              end
              end
              end
            end
            )
          end
        end
    end
  done;
  (match !note with
   | Some (at, was, by) -> spot_deposit at was by !l
   | None -> ());
  !l



(* trace entry: C kernel for eligible opaque scenes (flake/clamp
   override keep the OCaml path), else trace_ocaml unchanged *)
let trace sc o0 d0 rng =
  let handle = trace_kernel_handle sc in
  match handle with
  | Some h ->
    let clampv = (match !clamp_override with
                  | Some c -> c | None -> -1.) in
    let flakev = (match !flake_pending with
                  | Some ft -> ft | None -> -1.) in
    flake_pending := None;
    (match trace_c h o0 d0 rng trace_io trace_rng_io !guide_want
             clampv flakev !pix_angle with
     | Some rad ->
       if !guide_want then begin
         guide_albedo := v3 trace_io.(11) trace_io.(12) trace_io.(13);
         guide_normal := v3 trace_io.(14) trace_io.(15) trace_io.(16);
         guide_fur := trace_io.(18) <> 0.
       end;
       trace_far := trace_io.(17);
       rad
     | None -> trace_ocaml sc o0 d0 rng)
  | None -> trace_ocaml sc o0 d0 rng

(* ---- denoiser (upstream denoise_prep/denoise/denoise_pass) ----
   Hot kernel in src/denoise_kernel.c (AVX-512/AVX lanes, flat
   planar buffers, scalar C borders/fallback): same algorithm, tap
   order and accumulation order as the scalar OCaml below, which is
   kept as denoise_scalar (BOB_DENOISE_SCALAR=1) for differential
   checks. Bit-identical for finite inputs. Build wiring: add
   denoise_kernel.c next to bvh_kernel.c in build.sh (cp line and
   both ocamlopt lines); -ffp-contract=off already there. *)
let denoise_on = ref false
let set_denoise b = denoise_on := b

external denoise_prep_c :
  float array -> float array -> float array -> int array -> unit
  = "caml_denoise_prep"
external denoise_f32_c :
  float array -> float array -> float array -> float array ->
  float array -> float array -> float array -> int array -> unit
  = "caml_denoise_f32_bc" "caml_denoise_f32"
external denoise_pp_c :
  float array -> float array -> int -> unit = "caml_denoise_pp"
external denoise_pass_c :
  float array -> float array -> float array -> float array ->
  float array -> float array -> float array -> float array ->
  float array -> float array -> float array -> int array -> unit
  = "caml_denoise_pass_bc" "caml_denoise_pass"
external denoise_light_c :
  float array -> float array -> float array -> float array ->
  float array -> int -> unit
  = "caml_denoise_light_bc" "caml_denoise_light"
external denoise_allow_c :
  float array -> float array -> int -> bool -> unit
  = "caml_denoise_allow"
external denoise_final_c :
  float array -> float array -> int -> unit = "caml_denoise_final"

(* wall ms spent in the most recent denoise (planar C kernel or
   scalar), for blender_common's render stats: its trace timer
   currently includes denoise and prints denoise=0.0ms. Wiring:
   after Render.render, report
     trace -. Render.last_denoise_ms ()  as trace= and
     Render.last_denoise_ms ()           as denoise=
   (call reset_denoise_ms before render if denoise may be off) *)
let last_denoise_ms_ref = ref 0.
let last_denoise_ms () = !last_denoise_ms_ref
let reset_denoise_ms () = last_denoise_ms_ref := 0.

(* ---- parallel rows by Unix.fork (upstream par_rows shape) ----
   Workers are child processes: each computes its chunk of row
   indices, marshals the result to a temp file, _exits; the parent
   assembles in chunk order and recomputes any failed chunk itself
   (loudly, on stderr). Per-pixel seeds do not depend on chunking,
   so parallel output is pixel-identical to serial. *)
let set_threads n = threads_want := n
let last_threads = ref 1
let last_thread_count () = !last_threads
let reset_thread_count () = last_threads := 1


let worker_count rows work =
  let want = if !threads_want > 0 then min !threads_want 256
             else core_count () in
  if work < 8192 then 1 else max 1 (min want rows)

type chunking = Interleaved | Blocks

let chunks_of nworkers h chunking =
  if nworkers <= 1 || h <= 0 then [Array.init h (fun i -> i)]
  else
    let nworkers = min nworkers h in
    match chunking with
    | Interleaved ->
      List.init nworkers (fun k ->
        Array.init ((h - k + nworkers - 1) / nworkers)
          (fun j -> k + j * nworkers))
    | Blocks ->
      let per = (h + nworkers - 1) / nworkers in
      List.init nworkers (fun k ->
        let lo = k * per in
        let hi = min h (lo + per) in
        Array.init (max 0 (hi - lo)) (fun j -> lo + j))
      |> List.filter (fun a -> Array.length a > 0)

let fork_rows nworkers h chunking f =
  let chunks = chunks_of nworkers h chunking in
  if List.length chunks <= 1 then List.map f chunks
  else begin
    flush stdout; flush stderr;
    let jobs = List.map (fun ys ->
      let file = Filename.temp_file "bob-rows-" ".bin" in
      match Unix.fork () with
      | 0 ->
        (try
           let r = f ys in
           let oc = open_out_bin file in
           Marshal.to_channel oc r [];
           flush oc; close_out oc;
           Unix._exit 0
         with _ -> Unix._exit 1)
      | pid -> (ys, file, pid)) chunks in
    List.map (fun (ys, file, pid) ->
      let ok = try
          match snd (Unix.waitpid [] pid) with
          | Unix.WEXITED 0 -> true | _ -> false
        with _ -> false in
      let r = if ok then
          (try
             let ic = open_in_bin file in
             let r = Marshal.from_channel ic in
             close_in ic; Some r
           with _ -> None)
        else None in
      (try Sys.remove file with _ -> ());
      match r with
      | Some r -> r
      | None ->
        Printf.eprintf
          "render: row worker failed, recomputing chunk in parent\n%!";
        f ys) jobs
  end

(* upstream apart() *)
let apart p q vp vq k rel least =
  let e = sub p q in
  (len2 e -. vp -. min vp vq)
  /. (k *. (vp +. vq) +. rel *. (len2 p +. len2 q) +. least)

(* One NLM pass: cur colour+var filtered against guide albedo/normal.
   Kernel [1 4 6 4 1]/16 separable over 5x5 taps [step] apart, 3x3
   patch colour distance, albedo/normal guide distances. *)
(* Rows [ys] (contiguous ascending) of one pass; result rows are
   local (row j of the result is image row ys.(j)). Tap order per
   pixel is unchanged, so blocked/parallel = serial exactly. *)
let denoise_pass_rows cur var alb nrm avar nvar w h step ys =
  let kernel = [| 0.0625; 0.25; 0.375; 0.25; 0.0625 |] in
  let nrows = Array.length ys in
  let n = nrows * w in
  let sums = Array.make (n * 3) 0. in
  let wsums = Array.make n 0. in
  let vsums = Array.make n 0. in
  let idx x y = y * w + x in
  let inside x y = x >= 0 && x < w && y >= 0 && y < h in
  (* apart() scalar-expanded, identical arithmetic *)
  let apart_s px py pz qx qy qz vp vq k rel least =
    let ex = px -. qx and ey = py -. qy and ez = pz -. qz in
    (ex *. ex +. ey *. ey +. ez *. ez -. vp -. min vp vq)
    /. (k *. (vp +. vq)
        +. rel *. ((px *. px +. py *. py +. pz *. pz)
                   +. (qx *. qx +. qy *. qy +. qz *. qz))
        +. least) in
  (* upstream apart() rel=0 (guide): (len2-min-0.5v)/(2.5v+least) *)
  let guide_s px py pz qx qy qz vp vq least =
    let ex = px -. qx and ey = py -. qy and ez = pz -. qz in
    (ex *. ex +. ey *. ey +. ez *. ez -. min vp vq
     -. 0.5 *. (vp +. vq))
    /. (2.5 *. (vp +. vq) +. least) in
  (* dmap rows the 3x3 patch can touch *)
  let ylo = if nrows = 0 then 0 else max 0 (ys.(0) - 1) in
  let yhi = if nrows = 0 then -1 else min (h - 1) (ys.(nrows - 1) + 1) in
  for ty = 0 to 4 do
    for tx = 0 to 4 do
      if abs (tx - 2) + abs (ty - 2) <= 3 then begin
      let ox = (tx - 2) * step and oy = (ty - 2) * step in
      let ky = kernel.(tx) *. kernel.(ty) in
      (* colour distance map for this tap, reused by the 3x3 patch *)
      let dmap = Array.make (max 0 (yhi - ylo + 1) * w) 0. in
      if not (tx = 2 && ty = 2) then
        for y = ylo to yhi do
          for x = 0 to w - 1 do
            let nx = x + ox and ny = y + oy in
            if inside nx ny then begin
              let ci = cur.(idx x y) and cj = cur.(idx nx ny) in
              dmap.(idx x (y - ylo)) <-
                apart_s ci.x ci.y ci.z cj.x cj.y cj.z
                        var.(idx x y) var.(idx nx ny)
                        0.5 2e-4 3e-6
            end
          done
        done;
      for ri = 0 to nrows - 1 do
        let y = ys.(ri) in
        for x = 0 to w - 1 do
          let nx = x + ox and ny = y + oy in
          if inside nx ny then begin
            let i = idx x y and j = idx nx ny in
            let li = idx x ri in
            let g =
              if tx = 2 && ty = 2 then ky
              else begin
                let top = max 0 (-oy) and end_ = min h (h - oy) in
                let lo = max 0 (-ox) and hi = min w (w - ox) in
                let m = ref 0. in
                for py = -1 to 1 do
                  let yy = min (max (y + py) top) (end_ - 1) in
                  for px = -1 to 1 do
                    let xx = min (max (x + px) lo) (hi - 1) in
                    m := !m +. dmap.(idx xx (yy - ylo))
                  done
                done;
                let m = !m /. 9. in
                let ai = alb.(i) and aj = alb.(j)
                and ni = nrm.(i) and nj = nrm.(j) in
                let sg = max 0.
                           (max (guide_s ai.x ai.y ai.z aj.x aj.y aj.z
                                         avar.(i) avar.(j) 0.006)
                                (guide_s ni.x ni.y ni.z nj.x nj.y nj.z
                                         nvar.(i) nvar.(j) 0.036)) in
                let ci = cur.(i) in
                let l = 1e-4 +. (ci.x *. ci.x +. ci.y *. ci.y
                                 +. ci.z *. ci.z) in
                let sg = sg *. ((l +. 2. *. var.(i)) /. (l +. 5. *. var.(i))) in
                let f = max (1. -. 0.25 *. max sg m) 0. in
                let f = f *. f in
                f *. f *. ky
              end in
            let cj = cur.(j) in
            sums.(li * 3) <- sums.(li * 3) +. cj.x *. g;
            sums.(li * 3 + 1) <- sums.(li * 3 + 1) +. cj.y *. g;
            sums.(li * 3 + 2) <- sums.(li * 3 + 2) +. cj.z *. g;
            wsums.(li) <- wsums.(li) +. g;
            vsums.(li) <- vsums.(li) +. var.(j) *. g *. g
          end
        done
      done
      end
    done
  done;
  (* flat float array: out.xyz, ovar per pixel (marshal-cheap) *)
  let out = Array.make (n * 4) 0. in
  for i = 0 to n - 1 do
    let r = 1. /. max wsums.(i) 1e-30 in
    out.(i * 4) <- sums.(i * 3) *. r;
    out.(i * 4 + 1) <- sums.(i * 3 + 1) *. r;
    out.(i * 4 + 2) <- sums.(i * 3 + 2) *. r;
    let v = vsums.(i) *. r *. r in
    out.(i * 4 + 3) <-
      sqrt (v *. sqrt (v *. var.(ys.(i / w) * w + i mod w)))
  done;
  out

let denoise_pass nworkers cur var alb nrm avar nvar w h step =
  let parts =
    if nworkers <= 1 || w * h < 65536 then
      let ys = Array.init h (fun i -> i) in
      [(ys, denoise_pass_rows cur var alb nrm avar nvar w h step ys)]
    else
      fork_rows nworkers h Blocks (fun ys ->
        (ys, denoise_pass_rows cur var alb nrm avar nvar w h step ys)) in
  let out = Array.make (w * h) zero and ovar = Array.make (w * h) 0. in
  List.iter (fun (ys, o) ->
    Array.iteri (fun ri y ->
      for x = 0 to w - 1 do
        let src = (ri * w + x) * 4 and dst = y * w + x in
        out.(dst) <- v3 o.(src) o.(src + 1) o.(src + 2);
        ovar.(dst) <- o.(src + 3)
      done) ys) parts;
  (out, ovar)

(* upstream denoise(): firefly prep, albedo filtered apart and divided
   out, colour passes step 1,2,4,8 with allow() variance scaling. *)
let denoise_scalar nworkers col var alb nrm avar nvar w h =
  let n = w * h in
  (* upstream denoise_prep reads the original rows and writes a
     fresh buffer: snapshot colour and all three variances *)
  let col0 = Array.copy col and var0 = Array.copy var
  and avar0 = Array.copy avar and nvar0 = Array.copy nvar in
  let col = Array.copy col and var = Array.copy var
  and avar = Array.copy avar and nvar = Array.copy nvar in
  let more = Array.make n 1. in
  let idx x y = y * w + x in
  for y = 0 to h - 1 do
    for x = 0 to w - 1 do
      let i = idx x y in
      let ci = col0.(i) in
      let nmax = ref zero and vs = ref zero and cs = ref zero in
      for ky = -1 to 1 do
        for kx = -1 to 1 do
          let xx = x + kx and yy = y + ky in
          if xx >= 0 && xx < w && yy >= 0 && yy < h then begin
            let j = idx xx yy in
            vs := add !vs (v3 var0.(j) avar0.(j) nvar0.(j));
            cs := add !cs col0.(j);
            if kx <> 0 || ky <> 0 then nmax := vmax !nmax col0.(j)
          end
        done
      done;
      let se = sqrt var0.(i) *. 2. in
      let cut v m = if v > m *. 2. +. 0.02 && se > v
                    then m *. 2. +. 0.02 else v in
      let q = v3 (cut ci.x !nmax.x) (cut ci.y !nmax.y) (cut ci.z !nmax.z) in
      let s = lum q /. max (lum ci) 1e-30 in
      let vs9 = mul !vs (1. /. 9.) in
      var.(i) <- max var0.(i) vs9.x *. s *. s;
      avar.(i) <- max avar0.(i) vs9.y;
      nvar.(i) <- max nvar0.(i) vs9.z;
      col.(i) <- q;
      let share = vs9.x /. (vs9.x +. len2 !cs /. 81. +. 1e-4) in
      more.(i) <- 1. +. 2.5 *. clamp ((share -. 0.07) *. 20.) 0. 1.
                  /. (1. +. 20000. *. (avar.(i) +. nvar.(i)))
    done
  done;
  (* albedo apart *)
  let (a1, av1) = denoise_pass nworkers alb avar alb nrm avar nvar w h 1 in
  let (alb_f, _) = denoise_pass nworkers a1 av1 alb nrm avar nvar w h 2 in
  let light = Array.init n (fun i ->
    let d = add alb_f.(i) (splat 0.2) in
    v3 (col.(i).x /. d.x) (col.(i).y /. d.y) (col.(i).z /. d.z)) in
  let lvar = Array.init n (fun i ->
    let d = add alb_f.(i) (splat 0.2) in
    var.(i) *. ((1. /. (d.x *. d.x) +. 1. /. (d.y *. d.y)
                 +. 1. /. (d.z *. d.z)) /. 3.)) in
  let (c, v) = denoise_pass nworkers light lvar alb nrm avar nvar w h 1 in
  let allow v undo =
    Array.init n (fun i -> v.(i) *. (if undo then 1. /. more.(i)
                                     else more.(i))) in
  let (c, v) = denoise_pass nworkers c (allow v false) alb nrm avar nvar w h 2 in
  let v = allow v true in
  let (c, v) = denoise_pass nworkers c v alb nrm avar nvar w h 4 in
  let (c, _) = denoise_pass nworkers c (allow v false) alb nrm avar nvar w h 8 in
  Array.init n (fun i -> had c.(i) (add alb_f.(i) (splat 0.2)))

(* C-kernel denoise: identical pipeline to denoise_scalar, but the
   buffers stay flat planar (x/y/z planes) between passes and the
   prep/passes run in denoise_kernel.c. Row blocks fork as before
   (Blocks = contiguous, which the kernel's y0/nrows shape wants);
   workers inherit the planar buffers copy-on-write. *)
(* planar in/out form of the C-kernel denoise below: col/alb/nrm
   are 3n x/y/z planes, result is the 3n denoised colour plane *)
let denoise_planar nworkers col_f var alb_f0 nrm_f avar nvar w h =
  let t0 = Unix.gettimeofday () in
  if Sys.getenv_opt "BOB_DENOISE_F64" <> Some "1" then begin
    (* upstream f32 denoise verbatim (denoise_kernel.c
       caml_denoise_f32); BOB_DENOISE_F64=1 keeps the old f64
       kernel below for differential checks *)
    let n = w * h in
    let out = Array.create_float (3 * n) in
    denoise_f32_c col_f var alb_f0 nrm_f avar nvar out
      [| w; h; max 1 nworkers;
         (if Sys.getenv_opt "BOB_DENOISE_GUIDE" = Some "0"
          then 0 else 1) |];
    last_denoise_ms_ref := (Unix.gettimeofday () -. t0) *. 1000.;
    out
  end else
  let t0 = Unix.gettimeofday () in
  let dtiming = Sys.getenv_opt "BOB_TIMING" <> None in
  let dlast = ref t0 in
  let dmark name =
    if dtiming then begin
      let now = Unix.gettimeofday () in
      Printf.eprintf "denoise %s %.1fms\n%!" name
        ((now -. !dlast) *. 1000.);
      dlast := now
    end in
  let n = w * h in
  let result =
    let pp_alb = Array.create_float n
    and pp_nrm = Array.create_float n in
    denoise_pp_c alb_f0 pp_alb n;
    denoise_pp_c nrm_f pp_nrm n;
    (* prep takes the three variances packed (colour, albedo,
       normal planes) and raises each to its 3x3 mean, upstream
       denoise_prep; unpack after *)
    let vars = Array.create_float (3 * n) in
    Array.blit var 0 vars 0 n;
    Array.blit avar 0 vars n n;
    Array.blit nvar 0 vars (2 * n) n;
    let more = Array.create_float n in
    denoise_prep_c col_f vars more [| w; h; max 1 nworkers |];
    dmark "pp+prep";
    let var = Array.sub vars 0 n
    and avar = Array.sub vars n n
    and nvar = Array.sub vars (2 * n) n in
    (* ping-pong pass buffers: 3 colour outs (alb_f must persist
       across the colour passes) + 2 ovar buffers, reused by all
       six passes instead of allocating per pass *)
    let out_a = Array.create_float (4 * n)
    and out_b = Array.create_float (4 * n)
    and out_c = Array.create_float (4 * n)
    and ov_a = Array.create_float n
    and ov_b = Array.create_float n in
    (* guide cache: raw max(sa,sn) per tap/pixel is constant
       across passes; steps 1/2 run twice (albedo then colour),
       so fill on the first, reuse on the second.  Bit-identical
       values; skipped for very large frames (25 planes each). *)
    let guide1, guide2 =
      if n <= 524288
         && Sys.getenv_opt "BOB_DENOISE_GUIDE" <> Some "0"
      then (Array.create_float (25 * n),
                           Array.create_float (25 * n))
      else ([||], [||]) in
    let pass cur cvar out ovar step guide gmode =
      denoise_pass_c cur cvar alb_f0 nrm_f avar nvar pp_alb pp_nrm
        out ovar guide
        [| w; h; step; 0; h; max 1 nworkers;
           (if guide = [||] then 0 else gmode) |];
      dmark (Printf.sprintf "pass%d" step);
      (out, ovar) in
    let (a1, av1) = pass alb_f0 avar out_a ov_a 1 guide1 1 in
    let (alb_f, _) = pass a1 av1 out_b ov_b 2 guide2 1 in
    let light = Array.create_float (3 * n)
    and lvar = Array.create_float n in
    denoise_light_c col_f alb_f var light lvar n;
    (* allow() scaled in place: each v is consumed by the next
       pass (or rescaled) exactly once, same arithmetic *)
    let allow v undo = denoise_allow_c v more n undo; v in
    let (c, v) = pass light lvar out_a ov_a 1 guide1 2 in
    let (c, v) = pass c (allow v false) out_c ov_b 2 guide2 2 in
    let v = allow v true in
    let (c, v) = pass c v out_a ov_a 4 [||] 0 in
    let (c, _) = pass c (allow v false) out_c ov_b 8 [||] 0 in
    denoise_final_c c alb_f n;
    dmark "light+allow+final";
    c in
  last_denoise_ms_ref := (Unix.gettimeofday () -. t0) *. 1000.;
  result
let denoise nworkers col var alb nrm avar nvar w h =
  if Sys.getenv_opt "BOB_DENOISE_SCALAR" = Some "1" then begin
    let t0 = Unix.gettimeofday () in
    let r = denoise_scalar nworkers col var alb nrm avar nvar w h in
    last_denoise_ms_ref := (Unix.gettimeofday () -. t0) *. 1000.;
    r
  end
  else begin
    let n = w * h in
    let flatten a =
      let f = Array.create_float (3 * n) in
      for i = 0 to n - 1 do
        let v = a.(i) in
        f.(i) <- v.x; f.(n + i) <- v.y; f.(2 * n + i) <- v.z
      done; f in
    let c = denoise_planar nworkers (flatten col) var (flatten alb)
              (flatten nrm) avar nvar w h in
    Array.init n (fun i -> v3 c.(i) c.(n + i) c.(2 * n + i))
  end


(* ------------------------------------------------------------------ camera / film *)

type camera = {
  eye : v3; look : v3; up : v3; fov_deg : float; (* vertical *)
  (* upstream Cam ortho_h (<=0 perspective) + frame right/up
     (frame_camera; zero = derive from eye/look/up) and
     render(transparent=true) straight-alpha RGBA *)
  ortho_h : float; right : v3; transparent : bool;
  focus0 : float; (* frame_camera focus before photograph *)
}

(* Lens (upstream Cam aperture/focus + photograph()): side table
   so [camera] is unchanged. aperture/focus in scene units;
   aperture 0 = unset (photo() then chooses an f/2.8-ish lens),
   aperture < 0 = explicitly sharp (upstream camera(aperture=0)
   becomes -1 in lang.rt and photograph() leaves it alone);
   focus <= 0 = |look-eye|, refocused by photograph() when
   photo && frames <= 1. Wiring: see file header. *)
type lens = {
  aperture : float; focus : float; photo : bool; frames : float;
}
let default_lens = { aperture = 0.; focus = 0.; photo = false;
                     frames = 1. }
let lens_ref = ref default_lens
let set_lens l = lens_ref := l
let get_lens () = !lens_ref

(* upstream frame_camera focus + photograph(): resolve the lens
   for this camera/scene to (aperture, focus). Auto-focus: the
   hit nearest to what the camera looks at, over a 17x17 grid
   of rays (bvh only, upstream traverse). Auto-aperture: sensor
   24mm high, far blur 0.3..4.5% of picture height; unit is
   metres per scene unit (air aunit, set by set_air). *)
let resolve_lens sc cam aspect =
  let l = !lens_ref in
  let fwd = norm (sub cam.look cam.eye) in
  let right = if cam.right = zero then norm (cross fwd cam.up)
              else cam.right in
  let up = if cam.right = zero then cross right fwd else cam.up in
  let tan_half = tan (cam.fov_deg *. pi /. 360.) in
  let focus = ref (if l.focus > 0. then l.focus
                   else if cam.focus0 > 0. then cam.focus0
                   else len (sub cam.look cam.eye)) in
  let aperture = ref l.aperture in
  if l.photo then begin
    if l.focus <= 0. && l.frames <= 1. then begin
      let aim = add cam.eye (mul fwd !focus) in
      let near = ref 1e300 in
      for i = 0 to 288 do
        let px = (float_of_int (i mod 17) -. 8.) /. 14. in
        let py = (float_of_int (i / 17) -. 8.) /. 14. in
        (* upstream photograph() goes through cam.ray (ortho
           origins across the frame) *)
        let (o, d) =
          if cam.ortho_h > 0. then
            (add (add cam.eye
                    (mul right (px *. cam.ortho_h *. aspect)))
                 (mul up (py *. cam.ortho_h)), fwd)
          else
            (cam.eye,
             norm (add (add fwd
                          (mul right (px *. aspect *. tan_half)))
                     (mul up (py *. tan_half)))) in
        match intersect sc.bvh o d 1e30 with
        | Some h ->
          let p = add o (mul d h.t) in
          let far = len (sub p aim) in
          if far < !near then begin
            near := far;
            focus := dot (sub p cam.eye) fwd
          end
        | None -> ()
      done
    end;
    if l.aperture = 0. then begin
      let unit = if !air_ref.aunit > 0. then !air_ref.aunit else 1. in
      let k = 2. *. !focus *. tan_half in
      aperture := clamp (0.0043 /. (tan_half *. unit))
                    (k *. 0.003) (k *. 0.045)
    end
  end;
  (!aperture, max !focus 1e-9)

(* upstream sample() lens disc: origin on a disc of diameter
   aperture around the eye, aimed at the pinhole ray's point on
   the focal plane. aperture <= 0: pinhole, no RNG draws.
   Exposed for blender_common's metering loop (upstream meter
   samples through the lens too). *)
let lens_ray eye fwd right up aperture focus d rng =
  if aperture <= 0. then (eye, d)
  else
    let fp = add eye (mul d (focus /. dot d fwd)) in
    let r = aperture *. 0.5 *. sqrt (rng_f rng) in
    let phi = 2. *. pi *. rng_f rng in
    let o = add (add eye (mul right (r *. cos phi)))
                (mul up (r *. sin phi)) in
    (o, norm (sub fp o))

(* upstream aces / agx / srgb *)
let aces x =
  clamp (x *. (2.51 *. x +. 0.03) /. (x *. (2.43 *. x +. 0.59) +. 0.14)) 0. 1.

let agx_curve x =
  let v = clamp ((log (max x 1e-10) *. 1.442695 +. 12.47393)
                 /. 16.5) 0. 1. in
  let v2 = v *. v in
  let v4 = v2 *. v2 in
  15.5 *. v4 *. v2 -. 40.14 *. v4 *. v +. 31.96 *. v4
  -. 6.868 *. v2 *. v +. 0.4298 *. v2 +. 0.1191 *. v -. 0.00232

let agx c =
  let r = agx_curve (0.8425 *. c.x +. 0.0784 *. c.y +. 0.0792 *. c.z)
  and g = agx_curve (0.0423 *. c.x +. 0.8785 *. c.y +. 0.0792 *. c.z)
  and b = agx_curve (0.0424 *. c.x +. 0.0784 *. c.y +. 0.8791 *. c.z) in
  let o = v3 (1.1969 *. r -. 0.098 *. g -. 0.099 *. b)
             (-.0.0529 *. r +. 1.1519 *. g -. 0.099 *. b)
             (-.0.053 *. r -. 0.098 *. g +. 1.1511 *. b) in
  v3 (max o.x 0. ** 2.2) (max o.y 0. ** 2.2) (max o.z 0. ** 2.2)

(* upstream film(): AgX with print contrast about mid grey;
   tone(6) mixes it with ACES per channel *)
let film c =
  let f x = 0.18 *. (max x 0. *. 6.) ** 1.3 in
  agx (v3 (f c.x) (f c.y) (f c.z))

let srgb x =
  let x = clamp x 0. 1. in
  if x <= 0.0031308 then 12.92 *. x
  else 1.055 *. (x ** (1. /. 2.4)) -. 0.055

type tonemap = Aces | Agx | Filmic | Film | Linear

(* ---- falling snow/rain (upstream drift/flake/cover/strew/smear) ----
   Screen-space flakes/drops: each candidate hangs in a repeating
   block of air that goes with the camera, is shaded by one short
   trace (flake_pending), then smeared over the picture depth-
   tested against each pixel sample's far. KEPT=12 numbers each:
   x0 y0 x1 y1 rad edge thick depth r g b uneven. *)

let kept = 12

(* upstream cover: three discs on one another *)
let cover rad edge u v long =
  let on = ref 0. in
  for k = 0 to 2 do
    let kf = float_of_int k in
    let r = max (rad +. edge *. (0.8 *. kf -. 0.8))
              (edge *. (0.3 +. 0.3 *. kf)) in
    let half = max (r *. r -. v *. v) 0. in
    on := !on +. (if long < 0. then half
                  else max (min (u +. sqrt half) long
                            -. max (u -. sqrt half) 0.) 0.)
  done;
  !on

type cam_frame = {
  cf_eye : v3; cf_fwd : v3; cf_right : v3; cf_up : v3;
  cf_tan_half : float; cf_focus : float; (* scene units *)
  cf_aperture : float; (* scene units, <=0 sharp *)
  cf_ortho_h : float; (* <=0 perspective *)
}

(* upstream Cam::see: rel in metres -> picture -1..1, k = pixels
   per metre factor (z); ortho k = unit/ortho_h *)
let cam_see cf rel =
  let k = if cf.cf_ortho_h > 0.
          then !air_ref.aunit /. cf.cf_ortho_h
          else 1. /. (max (dot rel cf.cf_fwd) 1e-4
                      *. cf.cf_tan_half) in
  v3 (dot rel cf.cf_right *. k) (dot rel cf.cf_up *. k) k

(* upstream flake(): numbers of candidate i, if the picture needs it.
   DOF blur from the resolved lens (cf_aperture/cf_focus): a flake
   off the focal plane spreads over rad=max(size,blur) with
   edge=min(size,blur)+0.55 and density diluted by the spread,
   exactly upstream; aperture<=0 gives blur=0 as before. *)
let flake sc cf i seed spp_f open_ w h =
  let a = !air_ref in
  let across = float_of_int w *. 0.5 and high = float_of_int h *. 0.5 in
  let s = ref (hash32 (Int32.of_int i)) in
  let u = let d1 = dice s in let d2 = dice s in
          let d3 = dice s in let d4 = dice s in
          d1 *. d2 *. d3 *. d4 in
  let (few, most, room, clump, hides, swings) =
    if a.rain then (0.00034, 0.003, 14000., 1., 0.8, 0.)
    else (0.0007, 0.007, 7000., 2.5, 0.9, 1.) in
  let r0 = min (-.log (u +. 1e-12) *. few) most *. a.size in
  let block = r0 *. room /. sqrt a.size in
  let r = if i mod 16 = 0 then r0 *. clump else r0 in
  let at = add (toss s) (splat 0.5) in
  let own = add (toss s) (splat 0.5) in
  let mm = r *. 1000. in
  let fall = if a.rain then 9.7 -. 9.5 *. exp (-.mm *. 1.2)
             else 0.55 +. 0.35 *. sqrt mm +. 0.5 *. own.x in
  let eye_m = mul cf.cf_eye a.aunit in
  let mid = add eye_m (mul cf.cf_fwd (block *. 0.42)) in
  let go = sub a.wind (v3 0. 0. fall) in
  let q = mul (sub (add (mul at block) (mul go a.atime)) mid)
            (1. /. block) in
  let q = sub q (v3 (floor (q.x +. 0.5)) (floor (q.y +. 0.5))
                    (floor (q.z +. 0.5))) in
  let side = max_comp (v3 (abs_float q.x) (abs_float q.y)
                          (abs_float q.z)) in
  let base = add mid (mul q block) in
  let rel = sub base eye_m in
  let at_mid = cam_see cf rel in
  let near = clamp (dot rel cf.cf_fwd /. (cf.cf_focus *. a.aunit)
                    *. 6. -. 0.5) 0. 1. in
  let reach = 1.2 +. at_mid.z *. 0.5 in
  if side > 0.49 || near <= 0. || abs_float at_mid.y > reach
     || abs_float at_mid.x *. high > reach *. across then None
  else begin
    let swing = min (0.004 +. 0.008 *. mm) 0.03 *. (0.4 +. own.y)
                *. swings in
    let pace = 4. +. 7. *. own.z in
    let f = Array.make kept 0. in
    let p = ref base and k = ref 0. in
    for j = 0 to 2 do
      let dt = open_ *. [| -0.5; 0.5; 0. |].(j) in
      let t = a.atime +. dt in
      let pp = add base (mul go dt) in
      let c = cos (pace *. t +. own.x *. 40.)
      and sn = sin (pace *. t +. own.x *. 40.) in
      let pp = add (add pp (fst (blow a pp t)))
                   (mul (v3 c sn (0.3 *. c *. sn)) swing) in
      let q = cam_see cf (sub pp eye_m) in
      k := q.z *. high;
      f.(j * 2) <- across +. q.x *. high;
      f.(j * 2 + 1) <- high -. q.y *. high;
      p := pp
    done;
    let z = dot (sub !p eye_m) cf.cf_fwd in
    let size_px = r *. !k in
    (* upstream: aperture*0.5*unit*|z/(focus*unit)-1|*k, z and
       k in metres/pixels-per-metre, focus/aperture scene units *)
    let blur = if cf.cf_ortho_h > 0. then 0.
               else max cf.cf_aperture 0. *. 0.5 *. a.aunit
                    *. abs_float
                         (z /. (cf.cf_focus *. a.aunit) -. 1.)
                    *. !k in
    let rad = max size_px blur and edge = min size_px blur +. 0.55 in
    let far_rad = rad +. edge in
    let spread = cover rad edge 0. 0. (-1.) /. 3. in
    let thick = min (size_px *. size_px /. spread) 1. *. hides *. near
                *. clamp (5. -. 10. *. side) 0. 1. in
    let thick = if rad > 0. then min thick (high *. 0.012 /. rad)
                else thick in
    let off a_ b_ half =
      abs_float (a_ +. b_ -. half *. 2.) -. abs_float (a_ -. b_)
      > (far_rad +. half) *. 2. in
    if thick < 0.002 || off f.(0) f.(2) across
       || off f.(1) f.(3) high then None
    else begin
      let at_scene = mul !p (1. /. a.aunit) in
      (* upstream flake ortho: origin pulled back along fwd *)
      let (o, d, far_off) =
        if cf.cf_ortho_h > 0. then
          let far_off = z /. a.aunit in
          (sub at_scene (mul cf.cf_fwd far_off), cf.cf_fwd,
           far_off)
        else
          (cf.cf_eye, norm (sub at_scene cf.cf_eye),
           len (sub at_scene cf.cf_eye)) in
      f.(4) <- rad; f.(5) <- edge; f.(6) <- thick;
      f.(7) <- z /. a.aunit;
      f.(11) <- size_px /. (size_px +. blur +. 1.) *. swings
                +. floor (own.x *. 1000.);
      let gleam = 1. +. 0.5 *. sin (pace *. a.atime *. 1.3
                                    +. own.y *. 40.) in
      let small = far_rad < 3. in
      if small && occluded sc.bvh o d far_off
      then None
      else begin
        let spp_f = if small then 1 else spp_f in
        let l = ref zero in
        (* upstream flake(): one Rng::new(seed ^ i, i) per flake,
           rng.start(n) per sample (Sobol first 24 dims) *)
        let rng = rng_new (Int64.of_int (seed lxor i))
                    (Int64.of_int i) in
        for n = 0 to spp_f - 1 do
          rng_start rng n;
          flake_pending := Some far_off;
          l := add !l (trace sc o d rng)
        done;
        flake_pending := None;
        let l = mul !l (gleam /. float_of_int spp_f) in
        f.(8) <- l.x; f.(9) <- l.y; f.(10) <- l.z;
        Some f
      end
    end
  end

(* upstream drift(): candidates from+1 .. from+1024 *)
let drift sc cf from seed spp_f open_ w h =
  let out = ref [] in
  for i = from + 1 to from + 1024 do
    match flake sc cf i seed spp_f open_ w h with
    | Some f -> out := f :: !out
    | None -> ()
  done;
  Array.concat (List.rev !out)

(* per-sample far depths, float32 packed (upstream Rows f32) *)
let far_set buf i v =
  let bits = Int32.bits_of_float v in
  for k = 0 to 3 do
    Bytes.set buf (i * 4 + k)
      (Char.chr (Int32.to_int
                   (Int32.logand (Int32.shift_right_logical bits
                                    (k * 8)) 0xFFl)))
  done
let far_get buf i =
  let bits = ref 0l in
  for k = 0 to 3 do
    bits := Int32.logor !bits
              (Int32.shift_left
                 (Int32.of_int (Char.code (Bytes.get buf (i * 4 + k))))
                 (k * 8))
  done;
  Int32.float_of_bits !bits

(* upstream smear(): one flake into row sums (5 channels/pixel) *)
let smear fall i far spp w y sum =
  let f k = fall.(i + k) in
  let (x0, y0, x1, y1, rad, edge, thick, depth) =
    (f 0, f 1, f 2, f 3, f 4, f 5, f 6, f 7) in
  let wide = rad +. edge in
  let dx = x1 -. x0 and dy = y1 -. y0 in
  let long = max (sqrt (dx *. dx +. dy *. dy)) 1e-3 in
  let cx = dx /. long and cy = dy /. long in
  let x_start = max 0 (int_of_float (floor (min x0 x1 -. wide))) in
  let x_end = min w (int_of_float (floor (max x0 x1 +. wide +. 1.))) in
  let turn = floor (f 11) in
  let odd = f 11 -. turn in
  for x = x_start to x_end - 1 do
    let qx = float_of_int x +. 0.5 -. x0
    and qy = float_of_int y +. 0.5 -. y0 in
    let u = qx *. cx +. qy *. cy
    and v = qy *. cx -. qx *. cy in
    let big = if odd > 0.4 then
                let ang = atan2 v (u -. clamp u 0. long) in
                1. -. odd *. (0.22 *. sin (3. *. ang +. turn)
                              +. 0.14 *. sin (5. *. ang +. turn *. 1.7))
              else 1. in
    let on = cover rad edge (u *. big) (v *. big) (long *. big)
             /. (3. *. long *. big) *. thick in
    if on > 0. then begin
      let seen = ref 0. in
      for s = 0 to spp - 1 do
        if far_get far ((y * w + x) * spp + s) > depth
        then seen := !seen +. 1.
      done;
      let on = on *. !seen /. float_of_int spp in
      for k = 0 to 4 do
        let idx = w * k + x in
        let old = sum.(idx) in
        sum.(idx) <- old +. (if k < 3 then on *. f (k + 8)
                             else if k < 4 then on
                             else (1. -. old) *. on)
      done
    end
  done

(* upstream strew(): fall colour (premultiplied by hides) and
   transmittance per pixel *)
let strew fall far spp w h =
  let col = Array.make (w * h) zero in
  let trans = Array.make (w * h) 1. in
  let nflakes = Array.length fall / kept in
  for y = 0 to h - 1 do
    let sum = Array.make (w * 5) 0. in
    let yc = float_of_int y +. 0.5 in
    for fi = 0 to nflakes - 1 do
      let i = fi * kept in
      let y0 = fall.(i + 1) and y1 = fall.(i + 3) in
      if abs_float (yc -. (y0 +. y1) *. 0.5)
         <= abs_float (y1 -. y0) *. 0.5 +. fall.(i + 4) +. fall.(i + 5)
      then smear fall i far spp w y sum
    done;
    for x = 0 to w - 1 do
      let hides = sum.(w * 4 + x) in
      let denom = max sum.(w * 3 + x) 1e-9 in
      col.(y * w + x) <- mul (v3 sum.(x) sum.(w + x) sum.(w * 2 + x))
                           (hides /. denom);
      trans.(y * w + x) <- 1. -. hides
    done
  done;
  (col, trans)

(* ------------------------------------------------------------------ render *)

type row_data = {
  rd_ys : int array;
  (* 12 floats/pixel: col xyz, var, alb xyz, nrm xyz, avar, nvar;
     two-pass raw rows are 14: ac3 l2 aa3 l2 an3 l2 hits furry *)
  rd_data : float array;
  rd_far : Bytes.t; (* float32 per pixel-sample, empty if no fall *)
  rd_spots : int64 array; (* first-pass stored light, else empty *)
}
(* two-pass state for compute_rows_ocaml (set before fork/threads;
   C batch reads its own job fields instead) *)
let tp_some = ref 0 (* >0: two-pass, first-pass sample count *)
let tp_pass = ref 0 (* 1 recording, 2 using *)
let tp_counts : int array ref = ref [||] (* extra per pixel, full image *)
let tp_raw : float array ref = ref [||] (* first-pass sums, full image *)
let tp_spots_in : int64 array ref = ref [||]

(* upstream bloom()/lens() on planar colour (3n planes), applied
   after denoise, before tonemap; set_film_effects lens bloom
   (bloom < 0 = auto: night scenes) *)
let film_lens_k = ref 0. and film_bloom_k = ref (-1.)
let set_film_effects lens bloom =
  film_lens_k := lens; film_bloom_k := bloom
let bloom_planar c w h k thr =
  let n = w * h in
  let out = Array.copy c and cur = Array.create_float (3 * n) in
  for i = 0 to n - 1 do
    let x = c.(i) and y = c.(n + i) and z = c.(2 * n + i) in
    let mx = max x (max y z) in
    let f = max (mx -. thr) 0. /. max mx 1e-9 in
    cur.(i) <- x *. f; cur.(n + i) <- y *. f;
    cur.(2 * n + i) <- z *. f;
    out.(i) <- x -. x *. f *. k;
    out.(n + i) <- y -. y *. f *. k;
    out.(2 * n + i) <- z -. z *. f *. k
  done;
  let r = ref (max (h / 360) 1) and wt = ref 0.55 in
  for p = 0 to 11 do
    let (nlines, len, es, ls) =
      if p mod 2 = 0 then (h, w, 1, w) else (w, h, w, 1) in
    let pre = Array.create_float (3 * (len + 1)) in
    for l = 0 to nlines - 1 do
      for ch = 0 to 2 do
        let base = ch * n + l * ls and pb = ch * (len + 1) in
        pre.(pb) <- 0.;
        for i = 0 to len - 1 do
          pre.(pb + i + 1) <- pre.(pb + i) +. cur.(base + i * es)
        done;
        for i = 0 to len - 1 do
          let a = if i > !r then i - !r else 0 in
          let b = min (i + !r + 1) len in
          cur.(base + i * es) <-
            (pre.(pb + b) -. pre.(pb + a)) /. float_of_int (b - a)
        done
      done
    done;
    if (p + 1) mod 4 = 0 then begin
      let kw = k *. !wt in
      for i = 0 to 3 * n - 1 do
        out.(i) <- out.(i) +. cur.(i) *. kw
      done;
      r := !r * 4;
      wt := if p + 1 < 8 then 0.3 else 0.15
    end
  done;
  out
let lens_planar c w h k tan_half seed =
  let n = w * h in
  let cx = float_of_int w *. 0.5 and cy = float_of_int h *. 0.5 in
  let bil ch x y =
    let fx = clamp (x -. 0.5) 0. (float_of_int w -. 1.001)
    and fy = clamp (y -. 0.5) 0. (float_of_int h -. 1.001) in
    let x0 = int_of_float fx and y0 = int_of_float fy in
    let tx = fx -. floor fx and ty = fy -. floor fy in
    let row yy =
      let i = min yy (h - 1) * w in
      let at xx = c.(ch * n + i + min xx (w - 1)) in
      at x0 *. (1. -. tx) +. at (x0 + 1) *. tx in
    row y0 *. (1. -. ty) +. row (y0 + 1) *. ty in
  let out = Array.create_float (3 * n) in
  let e = k *. 0.002 in
  for yi = 0 to h - 1 do
    for xi = 0 to w - 1 do
      let i = yi * w + xi in
      let dx = float_of_int xi +. 0.5 -. cx
      and dy = float_of_int yi +. 0.5 -. cy in
      let t2 = (dx *. dx +. dy *. dy) /. (cy *. cy)
               *. tan_half *. tan_half in
      let v = (1. +. k *. (1. /. ((1. +. t2) *. (1. +. t2)) -. 1.))
              *. (1. +. k *. 0.08 *. (hash3 xi yi seed -. 0.5)) in
      out.(i) <- bil 0 (cx +. dx *. (1. +. e)) (cy +. dy *. (1. +. e)) *. v;
      out.(n + i) <- c.(n + i) *. v;
      out.(2 * n + i) <-
        bil 2 (cx +. dx *. (1. -. e)) (cy +. dy *. (1. -. e)) *. v
    done
  done;
  out
let film_effects_planar sc c w h exposure tan_half seed =
  let bl =
    if !film_bloom_k >= 0. then !film_bloom_k
    else if sc.world.sun_strength <= 0.
            && max_comp sc.world.horizon *. sc.world.strength < 0.2
    then 0.15 else 0. in
  let c = if bl > 0.
          then bloom_planar c w h (min bl 1.) (1. /. exposure)
          else c in
  if !film_lens_k > 0.
  then lens_planar c w h !film_lens_k tan_half seed else c

(* Exposure metering level (upstream meter): mean over pixels of
   min(spp4 pixel-mean luminance, 4) on a 30-row quick render,
   w = clamp(30*aspect, 8, 80). Same seeds/jitter/formula as the
   former serial loop in blender_common; rows run on threads
   (C trace_one releases the lock) or forked workers (OCaml
   trace), per-pixel values summed serially in order, so the
   level is identical either way. pix_angle is the caller's
   (full-frame), as before. *)
let meter_level sc cam aspect seed =
  spot_exp := 1.; (* upstream meter ctx.exp before assignment *)
  spot_words := [||];
  let sc = apply_world_sun sc in
  let mh = 30 in
  let mw = max 8 (min 80 (int_of_float (30. *. aspect))) in
  let fwd = norm (sub cam.look cam.eye) in
  let right = if cam.right = zero then norm (cross fwd cam.up)
              else cam.right in
  let up = if cam.right = zero then cross right fwd else cam.up in
  let tan_half = tan (cam.fov_deg *. pi /. 360.) in
  let pix = !pix_angle in
  (* upstream meter() samples through sample(): lens disc
     (not ortho), transparent hit rays only *)
  let (aperture, focus) = resolve_lens sc cam aspect in
  let handle = trace_kernel_handle sc in
  let row_vals ys =
    let io = Array.make 21 0. and rio = Array.make 23 0 in
    Array.map (fun y ->
      Array.init mw (fun x ->
        let psum = ref 0. and hits = ref 0 in
        let rng = rng_pixel seed (y * mw + x) in
        for s_i = 0 to 3 do
          rng_start rng s_i;
          let jx = rng_f rng in let jy = rng_f rng in
          let (o, d) =
            if cam.ortho_h > 0. then
              let px = (float_of_int x +. jx)
                       /. float_of_int mw *. 2. -. 1. in
              let py = 1. -. (float_of_int y +. jy)
                              /. float_of_int mh *. 2. in
              (add (add cam.eye
                      (mul right (px *. cam.ortho_h *. aspect)))
                   (mul up (py *. cam.ortho_h)), fwd)
            else begin
              let u = (2. *. ((float_of_int x +. jx)
                               /. float_of_int mw) -. 1.)
                      *. aspect *. tan_half in
              let v = (1. -. 2. *. ((float_of_int y +. jy)
                                     /. float_of_int mh))
                      *. tan_half in
              let d = norm (add (add fwd (mul right u))
                                (mul up v)) in
              if aperture <= 0. then (cam.eye, d)
              else lens_ray cam.eye fwd right up aperture focus
                     d rng
            end in
          let rad = match handle with
            | Some h ->
              (match trace_c h o d rng io rio false
                       (-1.) (-1.) pix with
               | Some r -> r
               | None -> trace_ocaml sc o d rng)
            | None -> trace_ocaml sc o d rng in
          (* trace_far: C path io.(17), OCaml !trace_far *)
          let far = match handle with
            | Some _ -> io.(17) | None -> !trace_far in
          if not (cam.transparent && far > 1e29) then begin
            let rad = if Float.is_finite rad.x
                         && Float.is_finite rad.y
                         && Float.is_finite rad.z
                      then rad else zero in
            psum := !psum +. lum rad;
            incr hits
          end
        done;
        min (!psum /. float_of_int (max !hits 1)) 4.)) ys in
  let nworkers =
    let want = if !threads_want > 0 then min !threads_want 256
               else core_count () in
    max 1 (min want mh) in
  (* C metering rows, bit-identical arithmetic (trace_kernel.c);
     falls back to the OCaml loop below when unavailable *)
  let c_vals =
    match handle with
    | Some h ->
      let vals = Array.make (mh * mw) 0. in
      let params = [| cam.eye.x; cam.eye.y; cam.eye.z;
                      fwd.x; fwd.y; fwd.z;
                      right.x; right.y; right.z;
                      up.x; up.y; up.z;
                      tan_half; aspect; pix;
                      cam.ortho_h; aperture; focus;
                      (if cam.transparent then 1. else 0.) |] in
      if trace_meter h.tk params [| mw; mh; nworkers; seed |] vals
      then Some vals else None
    | None -> None in
  match c_vals with
  | Some vals ->
    let sum = ref 0. and n = ref 1e-9 in
    Array.iter (fun v ->
      if not cam.transparent || v > 0. then begin
        sum := !sum +. min v 4.; n := !n +. 1.
      end) vals;
    !sum /. !n
  | None ->
  let parts =
    match handle with
    | Some _ when nworkers > 1 ->
      let chunks = chunks_of nworkers mh Interleaved in
      let results = Array.make (List.length chunks) None in
      let threads = List.mapi (fun i ys ->
        Thread.create (fun () ->
          results.(i) <- Some (row_vals ys)) ()) chunks in
      List.iter Thread.join threads;
      List.mapi (fun i ys ->
        match results.(i) with
        | Some r -> r
        | None -> row_vals ys) chunks
    | _ -> fork_rows nworkers mh Interleaved row_vals in
  let vals = Array.make (mh * mw) 0. in
  List.iter2 (fun ys rows ->
    Array.iteri (fun ri y ->
      Array.blit rows.(ri) 0 vals (y * mw) mw) ys)
    (chunks_of nworkers mh Interleaved) parts;
  let sum = ref 0. and n = ref 1e-9 in
  Array.iter (fun v ->
    if not cam.transparent || v > 0. then begin
      sum := !sum +. min v 4.; n := !n +. 1.
    end) vals;
  !sum /. !n

(* Render w*h RGB bytes. spp honoured exactly, NO cap (upstream
   parity: sample count is the caller's; jittered sub-pixel
   samples). Rows fork across cores (set_threads/BOB_THREADS to
   override, 1 = serial); result pixel-identical either way. *)
let render sc cam w h spp exposure tonemap seed =
  let sc = apply_world_sun sc in
  let spp = max spp 1 in
  let fwd = norm (sub cam.look cam.eye) in
  let right = if cam.right = zero then norm (cross fwd cam.up)
              else cam.right in
  let up = if cam.right = zero then cross right fwd else cam.up in
  let tan_half = tan (cam.fov_deg *. pi /. 360.) in
  pix_angle := tan_half *. 2. /. float_of_int h;
  let aspect = float_of_int w /. float_of_int h in
  let a = !air_ref in
  let want_fall = a.much > 0. in
  let nworkers = worker_count h (w * h * spp) in
  last_threads := nworkers;
  (* emissive table + lens resolved in the parent, before any
     fork, so workers inherit both *)
  ignore (ensure_emitters sc);
  let (aperture, focus) = resolve_lens sc cam aspect in
  let cf = { cf_eye = cam.eye; cf_fwd = fwd; cf_right = right;
             cf_up = up; cf_tan_half = tan_half;
             cf_focus = focus; cf_aperture = aperture;
             cf_ortho_h = cam.ortho_h } in
  (* upstream: flakes first, one path each, clamp 0.4/exp;
     shutter open a quarter frame (rain half), 6 paths a flake.
     Drift seed upstream is the frame moment. *)
  let fall =
    if not want_fall then [||]
    else begin
      let fps = if a.fps > 0. then a.fps else 30. in
      let open_ = (if a.shutter > 0. then a.shutter
                   else if a.rain then 0.5 else 0.25) /. fps in
      let spp_f = if a.shutter > 0. then 1 else 6 in
      let nchunks = min (int_of_float
                           (a.much *. (if a.rain then 200. else 600.)))
                      100000 in
      let (moment, _, _) = !moment_state in
      clamp_override := Some (0.4 /. max exposure 1e-9);
      (* C drift (candidate generation + shading in trace_kernel.c,
         render.ml flake/drift verbatim) on threads when the scene
         is kernel-eligible; BOB_DRIFT_C=0 or ineligible scenes
         keep the OCaml fork path bit for bit *)
      let drift_handle =
        if Sys.getenv_opt "BOB_DRIFT_C" = Some "0" then None
        else trace_kernel_handle sc in
      let parts = match drift_handle with
        | Some th ->
          let job = [| cf.cf_eye.x; cf.cf_eye.y; cf.cf_eye.z;
                       cf.cf_fwd.x; cf.cf_fwd.y; cf.cf_fwd.z;
                       cf.cf_right.x; cf.cf_right.y; cf.cf_right.z;
                       cf.cf_up.x; cf.cf_up.y; cf.cf_up.z;
                       cf.cf_tan_half; cf.cf_focus; cf.cf_aperture;
                       open_; 0.4 /. max exposure 1e-9;
                       !pix_angle; cam.ortho_h |] in
          let run_chunk k =
            let out = Array.create_float (1024 * 12) in
            let kept = trace_drift th.tk job
                [| k * 1024; moment; spp_f; w; h |] out in
            if kept < 0 then drift sc cf (k * 1024) moment spp_f open_ w h
            else Array.sub out 0 (kept * 12) in
          let chunks = chunks_of nworkers nchunks Blocks in
          if List.length chunks <= 1 then
            List.map (fun ks -> Array.concat
              (Array.to_list (Array.map run_chunk ks))) chunks
          else begin
            let results = Array.make (List.length chunks) None in
            let threads = List.mapi (fun i ks ->
              Thread.create (fun () ->
                results.(i) <- Some (Array.concat
                  (Array.to_list (Array.map run_chunk ks)))) ())
              chunks in
            List.iter Thread.join threads;
            List.mapi (fun i _ -> match results.(i) with
              | Some r -> r | None -> [||]) chunks
          end
        | None ->
          fork_rows nworkers nchunks Blocks (fun ks ->
            Array.concat
              (Array.to_list
                 (Array.map (fun k ->
                    drift sc cf (k * 1024) moment spp_f open_ w h) ks))) in
      clamp_override := None;
      Array.concat parts
    end in
  let expv = if !denoise_on && spp < 4096 then exposure else 0. in
  let stride = if cam.transparent then 13 else 12 in
  let (_, _, nmom_rows) = !moment_state in
  (* upstream Ctx::part: transparent moment colours weighed
     by coverage except a lone moment *)
  let part_flag = cam.transparent
                  && not (nmom_rows <= 1
                          && (let (mj,_,_) = !moment_state in mj = 0)) in
  spot_exp := expv;
  trace_set_exp expv;
  (* upstream 1.3.2 two_passes gate: denoise exposure, spp > 4,
     not part-weighed transparent moments, no falling air *)
  let two_pass = expv > 0. && spp > 4 && not part_flag
                 && not want_fall
                 && Sys.getenv_opt "BOB_TWOPASS" <> Some "0" in
  let spp_eff = if two_pass && !film_flag
                then spp - (max spp 10 - 10) / 5 else spp in
  let some = if !film_flag then 4
             else max 4 ((spp_eff + 10) / 7) in
  let compute_rows_ocaml ys =
    let nrows = Array.length ys in
    let tp = !tp_some > 0 in
    if tp && !tp_pass = 1 then begin
      spot_words := Array.make (3 * 131072) 0L; spot_known := 0
    end else if tp then begin
      spot_words := !tp_spots_in; spot_known := 4
    end else spot_words := [||];
    let data = Array.create_float
                 (nrows * w * (if tp then 14 else stride)) in
    let far = if want_fall then Bytes.create (nrows * w * spp * 4)
              else Bytes.empty in
    Array.iteri (fun ri y ->
      (* upstream render_row blocks of 8: shared sample goal
         spp/4 -> spp/2 -> spp by block roughness *)
      let from = ref 0 in
      while !from < w do
        let to_ = min (!from + 8) w in
        let bw = to_ - !from in
        let (mj, _, _) = !moment_state in
        let seed64 = Int64.add (Int64.of_int seed)
          (Int64.mul (Int64.of_int mj) 0x5851F42D4C957F2DL) in
        let rngs = Array.init bw (fun i ->
          rng_pixel64 seed64 (y * w + !from + i)) in
        let ac = Array.make (bw * 3) 0. and aa = Array.make (bw * 3) 0.
        and an = Array.make (bw * 3) 0. and l2 = Array.make (bw * 3) 0.
        and furry = Array.make bw 0 and hits = Array.make bw 0 in
        if tp && !tp_pass = 2 then
          for i = 0 to bw - 1 do
            let src = (y * w + !from + i) * 14 and b = i * 3 in
            ac.(b) <- !tp_raw.(src); ac.(b + 1) <- !tp_raw.(src + 1);
            ac.(b + 2) <- !tp_raw.(src + 2); l2.(b) <- !tp_raw.(src + 3);
            aa.(b) <- !tp_raw.(src + 4); aa.(b + 1) <- !tp_raw.(src + 5);
            aa.(b + 2) <- !tp_raw.(src + 6); l2.(b + 1) <- !tp_raw.(src + 7);
            an.(b) <- !tp_raw.(src + 8); an.(b + 1) <- !tp_raw.(src + 9);
            an.(b + 2) <- !tp_raw.(src + 10);
            l2.(b + 2) <- !tp_raw.(src + 11);
            hits.(i) <- int_of_float !tp_raw.(src + 12);
            furry.(i) <- int_of_float !tp_raw.(src + 13)
          done;
        let n = ref (if tp && !tp_pass = 2 then !tp_some else 0) in
        let goal = ref (if tp then !tp_some
                        else if want_fall || spp < 16 || expv <= 0.
                        then spp else spp / 4) in
        let least = ref 0.003 in
        let stop = ref false in
        while not !stop do
          let k = expv /. float_of_int !goal in
          let rough = ref 0. in
          for i = 0 to bw - 1 do
            let x = !from + i and rng = rngs.(i) in
            let goal_i = if tp && !tp_pass = 2
                         then !tp_some + !tp_counts.(y * w + x)
                         else !goal in
            for s = !n to goal_i - 1 do
              rng_start rng s;
              let jx = rng_f rng in let jy = rng_f rng in
              let (o, d) =
                if cam.ortho_h > 0. then
                  let px = (float_of_int x +. jx)
                           /. float_of_int w *. 2. -. 1. in
                  let py = 1. -. (float_of_int y +. jy)
                                  /. float_of_int h *. 2. in
                  (add (add cam.eye
                          (mul right
                             (px *. cam.ortho_h *. aspect)))
                       (mul up (py *. cam.ortho_h)), fwd)
                else begin
                  let u = (2. *. ((float_of_int x +. jx)
                                   /. float_of_int w) -. 1.)
                          *. aspect *. tan_half in
                  let v = (1. -. 2. *. ((float_of_int y +. jy)
                                         /. float_of_int h))
                          *. tan_half in
                  let dx = fwd.x +. right.x *. u +. up.x *. v
                  and dy = fwd.y +. right.y *. u +. up.y *. v
                  and dz = fwd.z +. right.z *. u +. up.z *. v in
                  let dl = sqrt (dx *. dx +. dy *. dy +. dz *. dz) in
                  let d = if dl < 1e-300 then zero
                          else let il = 1. /. dl in
                               v3 (dx *. il) (dy *. il) (dz *. il) in
                  if aperture <= 0. then (cam.eye, d)
                  else lens_ray cam.eye fwd right up
                         aperture focus d rng
                end in
              guide_want := !denoise_on;
              guide_albedo := zero; guide_normal := zero;
              guide_fur := false;
              let rad = trace sc o d rng in
              if want_fall then
                far_set far ((ri * w + x) * spp + s)
                  (if !trace_far < 0. then 1e30
                   else !trace_far *. dot d fwd);
              if !guide_fur then furry.(i) <- furry.(i) + 1;
              (* upstream sample(): transparent miss = alpha
                 only; non-finite = black *)
              if not (cam.transparent && !trace_far > 1e29) then begin
              let rad = if Float.is_finite rad.x
                           && Float.is_finite rad.y
                           && Float.is_finite rad.z
                        then rad else zero in
              let b = i * 3 in
              ac.(b) <- ac.(b) +. rad.x;
              ac.(b + 1) <- ac.(b + 1) +. rad.y;
              ac.(b + 2) <- ac.(b + 2) +. rad.z;
              l2.(b) <- l2.(b) +. (rad.x *. rad.x +. rad.y *. rad.y
                                    +. rad.z *. rad.z);
              let ga = if Float.is_finite !guide_albedo.x
                          && Float.is_finite !guide_albedo.y
                          && Float.is_finite !guide_albedo.z
                       then !guide_albedo else zero in
              let gn = if Float.is_finite !guide_normal.x
                          && Float.is_finite !guide_normal.y
                          && Float.is_finite !guide_normal.z
                       then !guide_normal else zero in
              aa.(b) <- aa.(b) +. ga.x;
              aa.(b + 1) <- aa.(b + 1) +. ga.y;
              aa.(b + 2) <- aa.(b + 2) +. ga.z;
              an.(b) <- an.(b) +. gn.x;
              an.(b + 1) <- an.(b + 1) +. gn.y;
              an.(b + 2) <- an.(b + 2) +. gn.z;
              l2.(b + 1) <- l2.(b + 1)
                +. (ga.x *. ga.x +. ga.y *. ga.y +. ga.z *. ga.z);
              l2.(b + 2) <- l2.(b + 2)
                +. (gn.x *. gn.x +. gn.y *. gn.y +. gn.z *. gn.z);
              hits.(i) <- hits.(i) + 1
              end
            done;
            let b = i * 3 in
            let mx = ac.(b) *. k and my = ac.(b + 1) *. k
            and mz = ac.(b + 2) *. k in
            let m = mx *. mx +. my *. my +. mz *. mz in
            let part = float_of_int hits.(i)
                       /. float_of_int !goal in
            rough := !rough +. part *. (1. -. part)
                     +. (l2.(b) *. k *. expv -. m)
                        /. (sqrt m +. 0.05)
          done;
          n := !goal;
          if tp || !n >= spp
             || !rough < !least *. float_of_int bw
          then stop := true
          else begin
            goal := (if !least > 0.01 then spp else spp / 2);
            least := 0.015
          end
        done;
        for i = 0 to bw - 1 do
          let x = !from + i and b = i * 3 in
          if tp then begin
            let pi_ = (ri * w + x) * 14 in
            data.(pi_) <- ac.(b); data.(pi_ + 1) <- ac.(b + 1);
            data.(pi_ + 2) <- ac.(b + 2); data.(pi_ + 3) <- l2.(b);
            data.(pi_ + 4) <- aa.(b); data.(pi_ + 5) <- aa.(b + 1);
            data.(pi_ + 6) <- aa.(b + 2); data.(pi_ + 7) <- l2.(b + 1);
            data.(pi_ + 8) <- an.(b); data.(pi_ + 9) <- an.(b + 1);
            data.(pi_ + 10) <- an.(b + 2);
            data.(pi_ + 11) <- l2.(b + 2);
            data.(pi_ + 12) <- float_of_int hits.(i);
            data.(pi_ + 13) <- float_of_int furry.(i)
          end else begin
          let pi_ = (ri * w + x) * stride in
          let inv = 1. /. float_of_int (max hits.(i) 1) in
          let part = float_of_int hits.(i) /. float_of_int !n in
          let cf = if part_flag then part else 1. in
          let col = v3 (ac.(b) *. inv) (ac.(b + 1) *. inv)
                       (ac.(b + 2) *. inv) in
          let alb = v3 (aa.(b) *. inv) (aa.(b + 1) *. inv)
                       (aa.(b + 2) *. inv) in
          let nrm = v3 (an.(b) *. inv) (an.(b + 1) *. inv)
                       (an.(b + 2) *. inv) in
          data.(pi_) <- col.x *. cf; data.(pi_ + 1) <- col.y *. cf;
          data.(pi_ + 2) <- col.z *. cf;
          data.(pi_ + 3) <- max (l2.(b) *. inv -. len2 col) 0. *. inv
                            *. (if furry.(i) > 0
                                then min (0.5 +. 1. /. float_of_int spp) 1.
                                else 1.)
                            *. cf *. cf;
          data.(pi_ + 4) <- alb.x *. cf;
          data.(pi_ + 5) <- alb.y *. cf;
          data.(pi_ + 6) <- alb.z *. cf;
          data.(pi_ + 7) <- nrm.x *. cf;
          data.(pi_ + 8) <- nrm.y *. cf;
          data.(pi_ + 9) <- nrm.z *. cf;
          data.(pi_ + 10) <- max (l2.(b + 1) *. inv -. len2 alb) 0.
                             *. inv *. cf *. cf;
          data.(pi_ + 11) <- max (l2.(b + 2) *. inv -. len2 nrm) 0.
                             *. inv *. cf *. cf;
          if cam.transparent then data.(pi_ + 12) <- part
          end
        done;
        from := to_
      done) ys;
    { rd_ys = ys; rd_data = data; rd_far = far;
      rd_spots = (if tp && !tp_pass = 1 then !spot_words
                  else [||]) } in
  (* C batch rows for eligible scenes (fall rows also: goal=spp
     and per-sample far depths written, as compute_rows_ocaml):
     identical seeds/jitter/accumulation/guide to compute_rows_ocaml *)
  let trace_batch_handle =
    if !flake_pending = None && !clamp_override = None
    then trace_kernel_handle sc else None in
  let compute_rows ys =
    match trace_batch_handle with
    | Some th ->
      let tp = !tp_some > 0 in
      let data = Array.create_float
                   (Array.length ys * w
                    * (if tp then 14 else stride)) in
      if tp && !tp_pass = 2 then
        Array.iteri (fun ri y ->
          Array.blit !tp_raw (y * w * 14) data (ri * w * 14)
            (w * 14)) ys;
      let far = if want_fall
                then Bytes.create (Array.length ys * w * spp * 4)
                else Bytes.empty in
      let job = [| cam.eye.x; cam.eye.y; cam.eye.z;
                   fwd.x; fwd.y; fwd.z;
                   right.x; right.y; right.z;
                   up.x; up.y; up.z;
                   tan_half; aspect; !pix_angle;
                   (if !denoise_on then 1. else 0.);
                   aperture; focus; expv;
                   (if want_fall then 1. else 0.);
                   cam.ortho_h;
                   (if cam.transparent then 1. else 0.);
                   (if part_flag then 1. else 0.) |] in
      let mj = (let (mj,_,_) = !moment_state in mj) in
      let ok = if tp then
                 trace_batch_ex th.tk job data
                   [| w; h; spp_eff; seed; mj; !tp_pass; !tp_some |]
                   ys !tp_counts
               else
                 trace_batch th.tk job data
                   [| w; h; spp; seed; mj |] ys far in
      if ok
      then { rd_ys = ys; rd_data = data; rd_far = far;
             rd_spots = [||] }
      else compute_rows_ocaml ys
    | None -> compute_rows_ocaml ys in
  (* batch rows run on OCaml threads: trace_batch releases the
     runtime lock and writes C-owned buffers, so no fork/marshal
     of the 12-floats-per-pixel row data; chunking and per-pixel
     seeds are the same, output identical to the fork path *)
  let run_parts () =
    match trace_batch_handle with
    | Some _ when nworkers > 1 ->
      let chunks = chunks_of nworkers h Interleaved in
      let results = Array.make (List.length chunks) None in
      let threads = List.mapi (fun i ys ->
        Thread.create (fun () ->
          results.(i) <- Some (try compute_rows ys
                               with _ -> compute_rows_ocaml ys)) ())
        chunks in
      List.iter Thread.join threads;
      List.mapi (fun i ys ->
        match results.(i) with
        | Some r -> r
        | None -> compute_rows_ocaml ys) chunks
    | _ -> fork_rows nworkers h Interleaved compute_rows in
  (* upstream two_passes + lack (1.3.2): first pass of [some]
     samples records stored light and tells where the rest go *)
  let parts =
    if not two_pass then begin tp_some := 0; run_parts () end
    else begin
      tp_some := some; tp_pass := 1;
      tp_counts := Array.make (w * h) 0;
      tp_raw := [||]; tp_spots_in := [||];
      (match trace_batch_handle with
       | Some _ -> trace_spots_init expv | None -> ());
      let parts1 = run_parts () in
      let raw = Array.create_float (w * h * 14) in
      List.iter (fun rd ->
        Array.iteri (fun ri y ->
          Array.blit rd.rd_data (ri * w * 14) raw (y * w * 14)
            (w * 14)) rd.rd_ys) parts1;
      tp_raw := raw;
      (* merge OCaml chunks' spots (words add, as upstream's
         atomic sums); C spots are already shared *)
      let merged = Array.make (3 * 131072) 0L in
      let any_ocaml_spots = ref false in
      List.iter (fun rd ->
        if Array.length rd.rd_spots = 3 * 131072 then begin
          any_ocaml_spots := true;
          for i = 0 to 3 * 131072 - 1 do
            merged.(i) <- Int64.add merged.(i) rd.rd_spots.(i)
          done
        end) parts1;
      let hits = match trace_batch_handle with
        | Some _ when not !any_ocaml_spots ->
          trace_spots_use 4
        | _ ->
          let acc = ref 0 in
          for i = 0 to 131071 do
            let n = Int64.to_int
                      (Int64.shift_right_logical
                         merged.(i * 3) 40) in
            if n >= 4 then acc := !acc + n
          done;
          !acc in
      (* lack: how much each pixel lacks, from the first pass *)
      let more = Array.create_float (w * h) in
      let sumx = ref 0. and sumy = ref 0. in
      let px i =
        let b = i * 14 in
        let hits_i = raw.(b + 12) in
        let inv = 1. /. max hits_i 1. in
        let col = v3 (raw.(b) *. inv) (raw.(b + 1) *. inv)
                     (raw.(b + 2) *. inv) in
        let var = max (raw.(b + 3) *. inv -. len2 col) 0.
                  *. inv in
        (col, var,
         v3 (raw.(b + 4) *. inv) (raw.(b + 5) *. inv)
            (raw.(b + 6) *. inv),
         v3 (raw.(b + 8) *. inv) (raw.(b + 9) *. inv)
            (raw.(b + 10) *. inv),
         hits_i /. float_of_int some, raw.(b + 13)) in
      for y = 0 to h - 1 do
        for x = 0 to w - 1 do
          let (_, _, alb_b, nrm_b, _, furry) = px (y * w + x) in
          let sx = ref 0. and sy = ref 0. and sz = ref 0.
          and seen = ref 0. in
          for k = 0 to 8 do
            let i = max 1 (min w (x + k mod 3)) - 1
            and j = max 1 (min h (y + k / 3)) - 1 in
            let (col_a, var_a, alb_a, nrm_a, cov_a, _) =
              px (j * w + i) in
            if cam.transparent then seen := !seen +. cov_a;
            if k <> 4 then begin
              let far = 1. +. 30.
                        *. (len2 (sub alb_a alb_b)
                            +. len2 (sub nrm_a nrm_b) *. 2.
                               /. (1. +. len2 nrm_b)) in
              let f = 1. /. (far *. far) +. 0.15 in
              sx := !sx +. len col_a *. f;
              sy := !sy +. var_a *. f;
              sz := !sz +. f
            end
          done;
          let v = !sy *. expv *. expv *. float_of_int some
                  /. (!sx *. expv +. !sz *. 0.05) in
          let c = !seen /. 9. in
          let edge = if cam.transparent then c *. (1. -. c)
                     else 0. in
          let v = v +. edge in
          let k = sqrt (min v 0.4) /. (!sz +. 1.) +. edge in
          let k = if furry > 0. then k *. 0.6 else k in
          more.(y * w + x) <- k;
          sumx := !sumx
                  +. min (sqrt v
                          *. (float_of_int spp_eff *. 2. +. 14.))
                         (float_of_int (spp_eff - some) *. 1.15);
          sumy := !sumy +. k
        done
      done;
      let all =
        if hits < w * h * some / 10 then begin
          (match trace_batch_handle with
           | Some _ -> trace_spots_clear () | None -> ());
          tp_spots_in := [||];
          min !sumx
              (float_of_int (w * h * (spp_eff - some)) *. 0.78)
        end else begin
          tp_spots_in := merged;
          !sumx *. 0.92
        end in
      let by = all /. (!sumy +. 1e-30) in
      let counts = Array.make (w * h) 0 in
      for y = 0 to h - 1 do
        let rest = ref 0.5 in
        for x = 0 to w - 1 do
          rest := !rest +. by *. more.(y * w + x);
          while !rest >= 1. do
            rest := !rest -. 1.;
            counts.(y * w + x) <- counts.(y * w + x) + 1
          done
        done
      done;
      tp_counts := counts; tp_pass := 2;
      let parts2 = run_parts () in
      tp_some := 0; tp_pass := 0; tp_counts := [||];
      tp_raw := [||]; tp_spots_in := [||];
      spot_words := [||];
      (* finalize raw sums to the usual planes *)
      List.map (fun rd ->
        let data = Array.create_float
                     (Array.length rd.rd_ys * w * stride) in
        Array.iteri (fun ri y ->
          for x = 0 to w - 1 do
            let b = (ri * w + x) * 14
            and pi_ = (ri * w + x) * stride in
            let d = rd.rd_data in
            let hits_i = d.(b + 12) in
            let inv = 1. /. max hits_i 1. in
            let ntot = float_of_int (some + counts.(y * w + x)) in
            let part = hits_i /. ntot in
            let cf = if part_flag then part else 1. in
            let col = v3 (d.(b) *. inv) (d.(b + 1) *. inv)
                         (d.(b + 2) *. inv) in
            let alb = v3 (d.(b + 4) *. inv) (d.(b + 5) *. inv)
                         (d.(b + 6) *. inv) in
            let nrm = v3 (d.(b + 8) *. inv) (d.(b + 9) *. inv)
                         (d.(b + 10) *. inv) in
            data.(pi_) <- col.x *. cf;
            data.(pi_ + 1) <- col.y *. cf;
            data.(pi_ + 2) <- col.z *. cf;
            data.(pi_ + 3) <- max (d.(b + 3) *. inv -. len2 col) 0.
                              *. inv
                              *. (if d.(b + 13) > 0.
                                  then min (0.5 +. 1. /. float_of_int spp_eff) 1.
                                  else 1.)
                              *. cf *. cf;
            data.(pi_ + 4) <- alb.x *. cf;
            data.(pi_ + 5) <- alb.y *. cf;
            data.(pi_ + 6) <- alb.z *. cf;
            data.(pi_ + 7) <- nrm.x *. cf;
            data.(pi_ + 8) <- nrm.y *. cf;
            data.(pi_ + 9) <- nrm.z *. cf;
            data.(pi_ + 10) <- max (d.(b + 7) *. inv -. len2 alb) 0.
                               *. inv *. cf *. cf;
            data.(pi_ + 11) <- max (d.(b + 11) *. inv -. len2 nrm) 0.
                               *. inv *. cf *. cf;
            if cam.transparent then data.(pi_ + 12) <- part
          done) rd.rd_ys;
        { rd with rd_data = data; rd_spots = [||] }) parts2
    end in
  let npix = w * h in
  (* upstream blend(): moments accumulate rows pre-denoise;
     last moment scales by 1/moments (variance by its square).
     Returns false when this moment only accumulated. *)
  let moment_blend col var alb nrm avar nvar fcol ftrans alpha =
    let (_, last, nmom) = !moment_state in
    if nmom <= 1 then true
    else begin
      let planes = [| col; var; alb; nrm; avar; nvar; fcol; ftrans;
                      alpha |] in
      let sizes = [| 3*npix; npix; 3*npix; 3*npix; npix; npix;
                     3*npix; npix; npix |] in
      let sum = match !moment_sum with
        | Some a when Array.length a = 17 * npix -> a
        | _ -> let a = Array.make (17 * npix) 0. in
               moment_sum := Some a; a in
      (* upstream blend(): transparent last moment divides the
         part-weighed colour/guide planes by the coverage sum
         (straight alpha again), variances by its square; the
         coverage and fall planes average over moments *)
      let cov = if cam.transparent && last
                then Array.init npix (fun i ->
                       alpha.(i) +. sum.(16 * npix + i))
                else [||] in
      let off = ref 0 in
      Array.iteri (fun pi pl ->
        let n = sizes.(pi) in
        if last then begin
          let k = 1. /. float_of_int nmom in
          for i = 0 to n - 1 do
            let kk =
              if pi < 6 && Array.length cov > 0
                 && cov.(i mod npix) > 0. then
                let c = 1. /. cov.(i mod npix) in
                if pi = 1 || pi = 4 || pi = 5 then c *. c else c
              else if pi = 1 || pi = 4 || pi = 5 then k *. k
              else k in
            pl.(i) <- (pl.(i) +. sum.(!off + i)) *. kk;
            sum.(!off + i) <- 0.
          done
        end else
          for i = 0 to n - 1 do
            sum.(!off + i) <- sum.(!off + i) +. pl.(i)
          done;
        off := !off + n) planes;
      last
    end in
  (* upstream alpha bytes from the coverage plane, before
     denoise/fall: min(255, trunc(alpha*255 + 0.5)) *)
  let alpha_bytes alpha =
    Bytes.init npix (fun i ->
      Char.chr (min 255 (int_of_float (alpha.(i) *. 255. +. 0.5)))) in
  (* upstream transparent fall finish on planar colour:
     had = alpha_byte/255, by = transmittance, all =
     1-(1-had)*by, colour = (c*by*had + fall)/max(all,1e-9),
     alpha byte from all. Returns the new alpha bytes. *)
  let fall_clear_planar dc fcol ftrans abytes =
    let out = Bytes.copy abytes in
    for i = 0 to npix - 1 do
      let had = float_of_int (Char.code (Bytes.get abytes i))
                /. 255. in
      let by = ftrans.(i) in
      let all = 1. -. (1. -. had) *. by in
      Bytes.set out i
        (Char.chr (min 255 (int_of_float (all *. 255. +. 0.5))));
      let by = by *. had in
      let d = max all 1e-9 in
      dc.(i) <- (dc.(i) *. by +. fcol.(i)) /. d;
      dc.(npix+i) <- (dc.(npix+i) *. by +. fcol.(npix+i)) /. d;
      dc.(2*npix+i) <- (dc.(2*npix+i) *. by +. fcol.(2*npix+i)) /. d
    done;
    out in
  (* planar finish for the batch path: assemble/denoise/tonemap
     on flat planes in C, no v3 record arrays; same values as
     the assembly below (fall/scalar-denoise keep that path) *)
  let fast_img =
    match trace_batch_handle with
    | Some _ when Sys.getenv_opt "BOB_DENOISE_SCALAR" <> Some "1" ->
      let col_f = Array.create_float (3 * npix)
      and var_f = Array.create_float npix
      and alb_f = Array.create_float (3 * npix)
      and nrm_f = Array.create_float (3 * npix)
      and avar_f = Array.create_float npix
      and nvar_f = Array.create_float npix
      and alpha_f = if cam.transparent
                    then Array.create_float npix else [||] in
      List.iter (fun rd ->
        trace_assemble rd.rd_data rd.rd_ys col_f var_f alb_f nrm_f
          avar_f nvar_f w alpha_f) parts;
      (* upstream rows carry fall colour/transmittance channels
         blended across shutter moments like the colour rows;
         transparent needs them for the alpha fall finish *)
      let (_, _, nmom0) = !moment_state in
      let (fcol_f, ftrans_f) =
        if Array.length fall = 0
           || (nmom0 <= 1 && not cam.transparent)
        then (Array.make (3*npix) 0., Array.make npix 1.)
        else begin
          let far = Bytes.create (npix * spp * 4) in
          List.iter (fun rd ->
            Array.iteri (fun ri y ->
              Bytes.blit rd.rd_far (ri * w * spp * 4) far
                (y * w * spp * 4) (w * spp * 4)) rd.rd_ys) parts;
          let (fc, ft) = strew fall far spp w h in
          let fcol = Array.create_float (3*npix) in
          for i = 0 to npix - 1 do
            fcol.(i) <- fc.(i).x; fcol.(npix+i) <- fc.(i).y;
            fcol.(2*npix+i) <- fc.(i).z
          done;
          (fcol, ft)
        end in
      Some (if not (moment_blend col_f var_f alb_f nrm_f avar_f nvar_f
                      fcol_f ftrans_f
                      (if cam.transparent then alpha_f
                       else Array.make npix 0.))
      then Bytes.empty
      else begin
      let abytes = if cam.transparent then alpha_bytes alpha_f
                   else Bytes.empty in
      let dc = if !denoise_on && spp < 4096
               then denoise_planar nworkers col_f var_f alb_f nrm_f
                      avar_f nvar_f w h
               else col_f in
      let abytes =
        if Array.length fall > 0 && nmom0 <= 1
           && not cam.transparent then begin
          let far = Bytes.create (npix * spp * 4) in
          List.iter (fun rd ->
            Array.iteri (fun ri y ->
              Bytes.blit rd.rd_far (ri * w * spp * 4) far
                (y * w * spp * 4) (w * spp * 4)) rd.rd_ys) parts;
          trace_strew fall far dc [| spp; w; h |];
          abytes
        end else if Array.length fall > 0 && cam.transparent then
          fall_clear_planar dc fcol_f ftrans_f abytes
        else if Array.length fall > 0 then begin
          for i = 0 to npix - 1 do
            dc.(i) <- dc.(i) *. ftrans_f.(i) +. fcol_f.(i);
            dc.(npix+i) <- dc.(npix+i) *. ftrans_f.(i)
                           +. fcol_f.(npix+i);
            dc.(2*npix+i) <- dc.(2*npix+i) *. ftrans_f.(i)
                             +. fcol_f.(2*npix+i)
          done;
          abytes
        end else abytes in
      (* upstream: no bloom/lens on transparent *)
      let dc = if cam.transparent then dc
               else film_effects_planar sc dc w h exposure
                      tan_half seed in
      let ch = if cam.transparent then 4 else 3 in
      let img = Bytes.create (w * h * ch) in
      trace_tonemap dc img abytes [| exposure |]
        [| w; h; (match tonemap with Aces -> 0 | Agx -> 1
                                     | Linear -> 2 | Filmic -> 3
                                     | Film -> 4); ch |];
      img
      end)
    | _ -> None in
  match fast_img with
  | Some img -> img
  | None ->
    begin
    let npix = w * h in
    let cols = Array.make npix zero and vars = Array.make npix 0. in
    let albs = Array.make npix zero and nrms = Array.make npix zero in
    let avars = Array.make npix 0. and nvars = Array.make npix 0. in
    let alphas = Array.make npix 0. in
    let far = if want_fall then Bytes.create (npix * spp * 4)
              else Bytes.empty in
    List.iter (fun rd ->
      Array.iteri (fun ri y ->
        for x = 0 to w - 1 do
          let src = (ri * w + x) * stride and dst = y * w + x in
          let d = rd.rd_data in
          cols.(dst) <- v3 d.(src) d.(src + 1) d.(src + 2);
          vars.(dst) <- d.(src + 3);
          albs.(dst) <- v3 d.(src + 4) d.(src + 5) d.(src + 6);
          nrms.(dst) <- v3 d.(src + 7) d.(src + 8) d.(src + 9);
          avars.(dst) <- d.(src + 10);
          nvars.(dst) <- d.(src + 11);
          if cam.transparent then alphas.(dst) <- d.(src + 12)
        done;
        if want_fall then
          Bytes.blit rd.rd_far (ri * w * spp * 4) far (y * w * spp * 4)
            (w * spp * 4)) rd.rd_ys) parts;
    let (moment_finished, fall_blended) =
      let col = Array.create_float (3*npix)
      and alb = Array.create_float (3*npix)
      and nrm = Array.create_float (3*npix) in
      for i = 0 to npix - 1 do
        col.(i) <- cols.(i).x; col.(npix+i) <- cols.(i).y;
        col.(2*npix+i) <- cols.(i).z;
        alb.(i) <- albs.(i).x; alb.(npix+i) <- albs.(i).y;
        alb.(2*npix+i) <- albs.(i).z;
        nrm.(i) <- nrms.(i).x; nrm.(npix+i) <- nrms.(i).y;
        nrm.(2*npix+i) <- nrms.(i).z
      done;
      let (fc, ft) =
        if Array.length fall = 0
        then (Array.make npix zero, Array.make npix 1.)
        else strew fall far spp w h in
      let fcol = Array.create_float (3*npix) in
      for i = 0 to npix - 1 do
        fcol.(i) <- fc.(i).x; fcol.(npix+i) <- fc.(i).y;
        fcol.(2*npix+i) <- fc.(i).z
      done;
      let fin = moment_blend col vars alb nrm avars nvars fcol ft
                  alphas in
      let fall_blended =
        (Array.init npix (fun i ->
           v3 fcol.(i) fcol.(npix+i) fcol.(2*npix+i)), ft) in
      if fin then
        for i = 0 to npix - 1 do
          cols.(i) <- v3 col.(i) col.(npix+i) col.(2*npix+i);
          albs.(i) <- v3 alb.(i) alb.(npix+i) alb.(2*npix+i);
          nrms.(i) <- v3 nrm.(i) nrm.(npix+i) nrm.(2*npix+i)
        done;
      (fin, fall_blended) in
    (* denoise in parent (passes fork row blocks), then strew the
       fall over it: what falls is not noise (upstream order) *)
    let dc = if !denoise_on && spp < 4096
             then denoise nworkers cols vars albs nrms avars nvars w h
             else cols in
    let abytes = if cam.transparent then alpha_bytes alphas
                 else Bytes.empty in
    let (dc, abytes) =
      if Array.length fall = 0 then (dc, abytes)
      else begin
        let (fcol, trans) = fall_blended in
        if cam.transparent then begin
          let flat = Array.create_float (3 * npix) in
          let ff = Array.create_float (3 * npix) in
          for i = 0 to npix - 1 do
            flat.(i) <- dc.(i).x; flat.(npix+i) <- dc.(i).y;
            flat.(2*npix+i) <- dc.(i).z;
            ff.(i) <- fcol.(i).x; ff.(npix+i) <- fcol.(i).y;
            ff.(2*npix+i) <- fcol.(i).z
          done;
          let ab = fall_clear_planar flat ff trans abytes in
          (Array.init npix (fun i ->
             v3 flat.(i) flat.(npix+i) flat.(2*npix+i)), ab)
        end else
          (Array.init npix (fun i ->
             add (mul dc.(i) trans.(i)) fcol.(i)), abytes)
      end in
    let dc =
      if cam.transparent
         || (!film_lens_k <= 0. && !film_bloom_k = 0.) then dc
      else begin
        let flat = Array.create_float (3 * npix) in
        for i = 0 to npix - 1 do
          flat.(i) <- dc.(i).x; flat.(npix + i) <- dc.(i).y;
          flat.(2 * npix + i) <- dc.(i).z
        done;
        let flat = film_effects_planar sc flat w h exposure
                     tan_half seed in
        Array.init npix (fun i ->
          v3 flat.(i) flat.(npix + i) flat.(2 * npix + i))
      end in
    let ch = if cam.transparent then 4 else 3 in
    let img = Bytes.create (w * h * ch) in
    for i = 0 to npix - 1 do
      let c = mul dc.(i) exposure in
      let c = match tonemap with
        | Aces -> v3 (aces (c.x *. 0.8)) (aces (c.y *. 0.8))
                     (aces (c.z *. 0.8))
        | Agx -> agx c
        | Filmic ->
          let f v = clamp (1. -. exp (-.v *. 1.2)) 0. 1. in
          v3 (f c.x) (f c.y) (f c.z)
        | Film ->
          let ag = film c in
          v3 (0.5 *. (ag.x +. aces (c.x *. 0.8)))
             (0.5 *. (ag.y +. aces (c.y *. 0.8)))
             (0.5 *. (ag.z +. aces (c.z *. 0.8)))
        | Linear -> c in
      Bytes.set img (i * ch)
        (Char.chr (int_of_float (clamp (srgb c.x) 0. 1. *. 255. +. 0.5)));
      Bytes.set img (i * ch + 1)
        (Char.chr (int_of_float (clamp (srgb c.y) 0. 1. *. 255. +. 0.5)));
      Bytes.set img (i * ch + 2)
        (Char.chr (int_of_float (clamp (srgb c.z) 0. 1. *. 255. +. 0.5)));
      if ch = 4 then Bytes.set img (i * 4 + 3) (Bytes.get abytes i)
    done;
    if moment_finished then img else Bytes.empty
    end
