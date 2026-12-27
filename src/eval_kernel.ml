(* eval_kernel.ml -- eval hot-kernel abstraction layer.
 *
 * Interface and implementation are separate: [KERNEL] is the
 * interface every backend implements; [C] is the landed backend
 * (src/eval_hot_kernel.c), [Ocaml] is the pure-OCaml reference
 * implementation (same semantics, used for differential checks
 * and explicit BOB_EVAL_KERNEL=ocaml), and [Sa] is the SA
 * backend slot behind the same signature -- NOT implemented yet:
 * selecting it (BOB_EVAL_KERNEL=sa) fails loudly at first use,
 * never silently falls back.  When the SA compiler lands, the
 * SA backend replaces the C one by implementing this signature
 * (flat index/offset arrays in, out-arrays out -- the shape an
 * SA kernel consumes) with no call-site change.
 *
 * Call sites use the dispatch wrappers at the bottom only.
 * Backend choice: BOB_EVAL_KERNEL=c|ocaml|sa, default c.
 * All backends are bit-exact against each other: same float
 * operations in the same accumulation order, same stable radix
 * order, same hash mixes. *)

module type KERNEL = sig
  val name : string
  val available : bool
  (* rand01 i seed: blender_common rand01 Int64 mix, [0,1) *)
  val rand01 : float -> float -> float
  (* stable sort of ord.(0..n-1) by keys.(ord.(i));
     csg.ml radix_ord.  n may be below Array.length ord
     (grow-only scratch ord arrays) *)
  val radix_ord : int array -> int array -> int -> unit
  (* in-place ascending sort of packed keys; mesh.ml sort_keys *)
  val sort_keys : int array -> unit
  (* bbox verts out: out = [|lox;loy;loz;hix;hiy;hiz|] *)
  val bbox : Math.v3 array -> float array -> unit
  (* transform verts mode params: new vertex array.
     mode 0 move [dx;dy;dz], 1 scale [sx;sy;sz],
     2 rot [cax;sax;cay;say;caz;saz] (x,y,z axis sequence),
     3 axis_y (x,z,-y), 4 axis_x (z,y,-x),
     5 affine 12 row-major coefficients *)
  val transform : Math.v3 array -> int -> float array -> Math.v3 array
  (* transform_chain verts ops: fused pipe transform chain,
     applied per vertex in chain order with the same formulas
     as sequential transform calls (bit-exact). ops is a flat
     float array: [0;dx;dy;dz] move, [1;sx;sy;sz] scale,
     [2;c;s] rotz, [3;cax;sax;cay;say;caz;saz] rot euler. *)
  val transform_chain : Math.v3 array -> float array -> Math.v3 array
  (* report_faces verts face_idx face_off out_f out_i:
     fast_report semantics; out_f=[|volume|],
     out_i=[|tris;boundary;nonmanifold;edges;shells;used|] *)
  val report_faces :
    Math.v3 array -> int array -> int array ->
    float array -> int array -> unit
  (* report_tris verts tri_idx out_f out_i: mesh.ml report
     semantics; out_f=[|volume;area|],
     out_i=[|boundary;nonmanifold;edges;shells;used|] *)
  val report_tris :
    Math.v3 array -> int array -> float array -> int array -> unit
  (* twice_faces verts face_idx face_off: >=4 doubled faces *)
  val twice_faces : Math.v3 array -> int array -> int array -> bool
  (* quad_splits verts face_idx face_off out_ws: mesh.ml
     quad_split per quad (0 non-quad, 1/2 warped, 3 flat) *)
  val quad_splits :
    Math.v3 array -> int array -> int array -> int array -> unit
  (* open_at verts face_idx face_off out: first boundary/
     non-manifold edge midpoint in first-seen order *)
  val open_at :
    Math.v3 array -> int array -> int array -> float array -> bool
  (* faces_stats verts face_idx face_off out_f out_i:
     report_faces + twice_faces + bbox, one call, plus exact
     Mesh.report tri volume/area when every face triangulates
     directly (tri / split quad with diagonal-flip rule /
     convex fan); then boundary/nonman/edges are tri counts.
     out_f=[fan_volume lox loy loz hix hiy hiz tri_volume area]
     out_i=[tris boundary nonman edges shells used twice tri_ok] *)
  val faces_stats :
    Math.v3 array -> int array -> int array ->
    float array -> int array -> unit
  (* terrain_grid nx ny params out: final z per grid vertex,
     row-major w=nx+3 skirt columns included (skirt z = zb).
     params=[sx sy height f seed oct ridged falloff long
             fx fy fr dip zb]; blender_common terrain body
     (value_noise fbm + normalise/falloff/flat) verbatim *)
  val terrain_grid : int -> int -> float array -> float array -> unit
  (* heat_spread link_idx link_off link_w own_b own_w share_b
     share_w hot: rig.ml weights diffusion rounds verbatim.
     share_b/share_w are 4 per vertex, hot 0/1 per vertex;
     all mutated in place *)
  val heat_spread :
    int array -> int array -> float array -> int array ->
    float array -> int array -> float array -> int array -> unit
  (* weld_join verts eps remap: csg.ml weld_flat's
     PGrid::join pass.  remap.(i) <- joined id of verts.(i);
     returns the representative verts in join order.
     Same cell arithmetic, bucket-chain order and
     nearest-cell-then-id tie break in every backend. *)
  val weld_join :
    Math.v3 array -> float -> int array -> Math.v3 array
end

(* ---------- OCaml reference backend ---------- *)
module Ocaml : KERNEL = struct
  let name = "ocaml"
  let available = true
  let rand01 i seed =
    let open Int64 in
    let mix x =
      let x = add x 0x9E3779B97F4A7C15L in
      let x = mul (logxor x (shift_right_logical x 30))
                0xBF58476D1CE4E5B9L in
      let x = mul (logxor x (shift_right_logical x 27))
                0x94D049BB133111EBL in
      logxor x (shift_right_logical x 31) in
    let h = mix (logxor (Int64.bits_of_float (i +. 0.))
                   (mix (Int64.bits_of_float (seed +. 0.)))) in
    float_of_int (to_int (shift_right_logical h 11))
    *. (1. /. 9007199254740992.)
  let radix_ord keys ord n =
    if n <= 384 then begin
      let sub = Array.sub ord 0 n in
      Array.stable_sort (fun a b -> compare keys.(a) keys.(b)) sub;
      Array.blit sub 0 ord 0 n
    end
    else begin
      let buf = Array.make n 0 in
      let cnt = Array.make 256 0 in
      let maxk = ref 0 and any_neg = ref false in
      for i = 0 to n - 1 do
        let k = keys.(ord.(i)) in
        if k < 0 then any_neg := true;
        let k = k land max_int in
        if k > !maxk then maxk := k
      done;
      (* a negative key's pattern has the sign bit set: it
         must take part in the top pass *)
      let passes = ref (if !any_neg then 8 else 1) in
      while !passes < 8 && (!maxk lsr (!passes * 8)) <> 0 do
        incr passes
      done;
      let src = ref ord and dst = ref buf in
      for pass = 0 to !passes - 1 do
        Array.fill cnt 0 256 0;
        let shift = pass * 8 in
        for i = 0 to n - 1 do
          let k = (keys.(!src.(i)) lsr shift) land 0xff in
          cnt.(k) <- cnt.(k) + 1
        done;
        let sum = ref 0 in
        for i = 0 to 255 do
          let c = cnt.(i) in cnt.(i) <- !sum; sum := !sum + c
        done;
        for i = 0 to n - 1 do
          let o = !src.(i) in
          let k = (keys.(o) lsr shift) land 0xff in
          !dst.(cnt.(k)) <- o; cnt.(k) <- cnt.(k) + 1
        done;
        let t = !src in src := !dst; dst := t
      done;
      if !src != ord then Array.blit !src 0 ord 0 n
    end
  let sort_keys a =
    let n = Array.length a in
    if n > 1 then begin
      let buf = Array.make n 0 in
      let count = Array.make 256 0 in
      let maxk = ref 0 and any_neg = ref false in
      Array.iter (fun k ->
        if k < 0 then any_neg := true;
        let k = k land max_int in
        if k > !maxk then maxk := k) a;
      let passes = ref (if !any_neg then 8 else 1) in
      while !passes < 8 && (!maxk lsr (!passes * 8)) <> 0 do
        incr passes
      done;
      let src = ref a and dst = ref buf in
      for pass = 0 to !passes - 1 do
        let shift = pass * 8 in
        Array.fill count 0 256 0;
        Array.iter (fun k ->
          let b = (k lsr shift) land 0xFF in
          count.(b) <- count.(b) + 1) !src;
        let sum = ref 0 in
        for i = 0 to 255 do
          let c = count.(i) in count.(i) <- !sum; sum := !sum + c
        done;
        Array.iter (fun k ->
          let b = (k lsr shift) land 0xFF in
          (!dst).(count.(b)) <- k; count.(b) <- count.(b) + 1) !src;
        let tmp = !src in src := !dst; dst := tmp
      done;
      if !src != a then Array.blit !src 0 a 0 n
    end
  let bbox verts out =
    if Array.length verts = 0 then Array.fill out 0 6 0.
    else begin
      let lo = ref verts.(0) and hi = ref verts.(0) in
      Array.iter (fun p ->
        lo := Math.vmin !lo p; hi := Math.vmax !hi p) verts;
      out.(0) <- !lo.Math.x; out.(1) <- !lo.Math.y;
      out.(2) <- !lo.Math.z; out.(3) <- !hi.Math.x;
      out.(4) <- !hi.Math.y; out.(5) <- !hi.Math.z
    end
  let transform verts mode prm =
    Array.map (fun q ->
      let x = q.Math.x and y = q.Math.y and z = q.Math.z in
      match mode with
      | 0 -> Math.v3 (x +. prm.(0)) (y +. prm.(1)) (z +. prm.(2))
      | 1 -> Math.v3 (x *. prm.(0)) (y *. prm.(1)) (z *. prm.(2))
      | 2 ->
          let (x, y, z) =
            (x, prm.(0) *. y -. prm.(1) *. z,
             prm.(1) *. y +. prm.(0) *. z) in
          let (x, y, z) =
            (prm.(2) *. x +. prm.(3) *. z, y,
             -.prm.(3) *. x +. prm.(2) *. z) in
          Math.v3 (prm.(4) *. x -. prm.(5) *. y)
                  (prm.(5) *. x +. prm.(4) *. y) z
      | 3 -> Math.v3 x z (-.y)
      | 4 -> Math.v3 z y (-.x)
      | _ -> Math.v3
               (((prm.(0) *. x +. prm.(1) *. y) +. prm.(2) *. z)
                +. prm.(3))
               (((prm.(4) *. x +. prm.(5) *. y) +. prm.(6) *. z)
                +. prm.(7))
               (((prm.(8) *. x +. prm.(9) *. y) +. prm.(10) *. z)
                +. prm.(11))) verts
  let transform_chain verts ops =
    let nops = Array.length ops in
    let rec go i x y z =
      if i >= nops then Math.v3 x y z
      else match int_of_float ops.(i) with
        | 0 -> go (i + 4) (x +. ops.(i+1)) (y +. ops.(i+2))
                 (z +. ops.(i+3))
        | 1 -> go (i + 4) (x *. ops.(i+1)) (y *. ops.(i+2))
                 (z *. ops.(i+3))
        | 2 -> let c = ops.(i+1) and sn = ops.(i+2) in
               (* rot(deg) is rx *)
               go (i + 3) x (c *. y -. sn *. z) (sn *. y +. c *. z)
        | _ -> let cax = ops.(i+1) and sax = ops.(i+2)
               and cay = ops.(i+3) and say = ops.(i+4)
               and caz = ops.(i+5) and saz = ops.(i+6) in
               let y1 = cax *. y -. sax *. z
               and z1 = sax *. y +. cax *. z in
               let x2 = cay *. x +. say *. z1
               and z2 = -.say *. x +. cay *. z1 in
               go (i + 7) (caz *. x2 -. saz *. y1)
                 (saz *. x2 +. caz *. y1) z2 in
    Array.map (fun q -> go 0 q.Math.x q.Math.y q.Math.z) verts
  (* shared edge counting for the two report ops *)
  let count_edges edges =
    let ne = Array.length edges in
    let fk = Array.make ne 0 and bk = Array.make ne 0 in
    let nf = ref 0 and nb = ref 0 in
    Array.iter (fun (u, v) ->
      if u < v then (fk.(!nf) <- (u lsl 32) lor v; incr nf)
      else (bk.(!nb) <- (v lsl 32) lor u; incr nb)) edges;
    let fk = Array.sub fk 0 !nf and bk = Array.sub bk 0 !nb in
    sort_keys fk; sort_keys bk;
    let boundary = ref 0 and nonman = ref 0 and unique = ref 0 in
    let i = ref 0 and j = ref 0 in
    while !i < !nf || !j < !nb do
      let key =
        if !j >= !nb || (!i < !nf && fk.(!i) <= bk.(!j))
        then fk.(!i) else bk.(!j) in
      let fw = ref 0 and bw = ref 0 in
      while !i < !nf && fk.(!i) = key do incr fw; incr i done;
      while !j < !nb && bk.(!j) = key do incr bw; incr j done;
      incr unique;
      if !fw + !bw = 1 then incr boundary
      else if not (!fw = 1 && !bw = 1) then incr nonman
    done;
    (!boundary, !nonman, !unique)
  let shells_used nv used parent =
    let rec root x = if parent.(x) = x then x
      else (parent.(x) <- root parent.(x); parent.(x)) in
    let shells = ref 0 and nused = ref 0 in
    for i = 0 to nv - 1 do
      if used.(i) then (incr nused; if root i = i then incr shells)
    done;
    (!shells, !nused)
  let report_faces verts fidx foff out_f out_i =
    let nv = Array.length verts in
    let nf = if Array.length foff = 0 then 0
             else Array.length foff - 1 in
    let parent = Array.init nv (fun i -> i) in
    let used = Array.make nv false in
    let root x =
      let r = ref x in
      while parent.(!r) <> !r do r := parent.(!r) done;
      let y = ref x in
      while parent.(!y) <> !r do
        let n = parent.(!y) in parent.(!y) <- !r; y := n
      done; !r in
    let nedges = ref 0 in
    for f = 0 to nf - 1 do
      nedges := !nedges + (foff.(f + 1) - foff.(f))
    done;
    let edges = Array.make !nedges (0, 0) in
    let at = ref 0 in
    let bump u v = edges.(!at) <- (u, v); incr at in
    let vol = ref 0. and tris = ref 0 in
    for f = 0 to nf - 1 do
      let s = foff.(f) and e = foff.(f + 1) in
      if e - s >= 1 then begin
        let a = fidx.(s) in
        used.(a) <- true;
        for j = s + 1 to e - 1 do
          let b = fidx.(j) in
          used.(b) <- true;
          bump fidx.(j - 1) b;
          let ra = root a and rb = root b in
          if ra <> rb then parent.(ra) <- rb
        done;
        bump fidx.(e - 1) a;
        if e - s >= 3 then begin
          let pa = verts.(a) in
          for j = s + 2 to e - 1 do
            incr tris;
            let pb = verts.(fidx.(j - 1)) and pc = verts.(fidx.(j)) in
            vol := !vol +. (pa.Math.x *.
              (pb.Math.y *. pc.Math.z -. pb.Math.z *. pc.Math.y)
              +. pa.Math.y *.
              (pb.Math.z *. pc.Math.x -. pb.Math.x *. pc.Math.z)
              +. pa.Math.z *.
              (pb.Math.x *. pc.Math.y -. pb.Math.y *. pc.Math.x))
          done
        end
      end
    done;
    let (boundary, nonman, unique) = count_edges edges in
    let (shells, nused) = shells_used nv used parent in
    out_f.(0) <- !vol /. 6.;
    out_i.(0) <- !tris; out_i.(1) <- boundary;
    out_i.(2) <- nonman; out_i.(3) <- unique;
    out_i.(4) <- shells; out_i.(5) <- nused
  let report_tris verts tidx out_f out_i =
    let nv = Array.length verts in
    let nt = Array.length tidx / 3 in
    let edges = Array.make (3 * nt) (0, 0) in
    let parent = Array.init nv (fun i -> i) in
    let used = Array.make nv false in
    let rec root x = if parent.(x) = x then x
      else (parent.(x) <- root parent.(x); parent.(x)) in
    let vol = ref 0. and ar = ref 0. in
    for t = 0 to nt - 1 do
      let a = tidx.(3 * t) and b = tidx.(3 * t + 1)
      and c = tidx.(3 * t + 2) in
      edges.(3 * t) <- (a, b); edges.(3 * t + 1) <- (b, c);
      edges.(3 * t + 2) <- (c, a);
      let pa = verts.(a) and pb = verts.(b) and pc = verts.(c) in
      vol := !vol +. (pa.Math.x *. (pb.Math.y *. pc.Math.z
                                    -. pb.Math.z *. pc.Math.y)
                      +. pa.Math.y *. (pb.Math.z *. pc.Math.x
                                       -. pb.Math.x *. pc.Math.z)
                      +. pa.Math.z *. (pb.Math.x *. pc.Math.y
                                       -. pb.Math.y *. pc.Math.x));
      let ux = pb.Math.x -. pa.Math.x and uy = pb.Math.y -. pa.Math.y
      and uz = pb.Math.z -. pa.Math.z
      and vx = pc.Math.x -. pa.Math.x and vy = pc.Math.y -. pa.Math.y
      and vz = pc.Math.z -. pa.Math.z in
      let cx = uy *. vz -. uz *. vy and cy = uz *. vx -. ux *. vz
      and cz = ux *. vy -. uy *. vx in
      ar := !ar +. sqrt (cx *. cx +. cy *. cy +. cz *. cz) *. 0.5;
      used.(a) <- true; used.(b) <- true; used.(c) <- true;
      parent.(root a) <- root b; parent.(root b) <- root c
    done;
    let (boundary, nonman, unique) = count_edges edges in
    let (shells, nused) = shells_used nv used parent in
    out_f.(0) <- !vol /. 6.; out_f.(1) <- !ar;
    out_i.(0) <- boundary; out_i.(1) <- nonman;
    out_i.(2) <- unique; out_i.(3) <- shells; out_i.(4) <- nused
  let twice_faces verts fidx foff =
    let open Int64 in
    let gold = 0x9E3779B97F4A7C15L in
    let hs = Array.map (fun v ->
      let h = mul (logxor 0L (bits_of_float v.Math.x)) gold in
      let h = logxor h (shift_right_logical h 29) in
      let h = mul (logxor h (bits_of_float v.Math.y)) gold in
      let h = logxor h (shift_right_logical h 29) in
      let h = mul (logxor h (bits_of_float v.Math.z)) gold in
      logxor h (shift_right_logical h 29)) verts in
    let nf = if Array.length foff = 0 then 0
             else Array.length foff - 1 in
    let size = ref 16 in
    while !size < nf * 2 do size := !size * 2 done;
    let set = Array.make !size 0L in
    let mask = !size - 1 in
    let n = ref 0 in
    for f = 0 to nf - 1 do
      let s = foff.(f) and e = foff.(f + 1) in
      if !n < 4 && e - s >= 1 then begin
        let h = ref 1L in
        let a = ref hs.(fidx.(e - 1)) in
        for j = s to e - 1 do
          let b = hs.(fidx.(j)) in
          let ee = mul (logxor (logor (shift_left !a 21)
                                       (shift_right_logical !a 43)) b)
                     gold in
          h := add !h (logxor ee (shift_right_logical ee 32));
          a := b
        done;
        let h = !h in
        let i = ref (to_int (logand (mul h gold) (of_int mask))) in
        while set.(!i) <> 0L && set.(!i) <> h do
          i := (!i + 1) land mask
        done;
        if set.(!i) = h then incr n;
        set.(!i) <- h
      end
    done;
    !n >= 4
  let quad_splits verts fidx foff out =
    let nf = if Array.length foff = 0 then 0
             else Array.length foff - 1 in
    for f = 0 to nf - 1 do
      let s = foff.(f) in
      out.(f) <-
        if foff.(f + 1) - s <> 4 then 0
        else begin
          let p0 = verts.(fidx.(s)) and p1 = verts.(fidx.(s + 1))
          and p2 = verts.(fidx.(s + 2)) and p3 = verts.(fidx.(s + 3)) in
          let nx = ((p0.Math.y -. p1.Math.y) *. (p0.Math.z +. p1.Math.z)
                    +. (p1.Math.y -. p2.Math.y) *. (p1.Math.z +. p2.Math.z))
                   +. (p2.Math.y -. p3.Math.y) *. (p2.Math.z +. p3.Math.z)
                   +. (p3.Math.y -. p0.Math.y) *. (p3.Math.z +. p0.Math.z)
          and ny = ((p0.Math.z -. p1.Math.z) *. (p0.Math.x +. p1.Math.x)
                    +. (p1.Math.z -. p2.Math.z) *. (p1.Math.x +. p2.Math.x))
                   +. (p2.Math.z -. p3.Math.z) *. (p2.Math.x +. p3.Math.x)
                   +. (p3.Math.z -. p0.Math.z) *. (p3.Math.x +. p0.Math.x)
          and nz = ((p0.Math.x -. p1.Math.x) *. (p0.Math.y +. p1.Math.y)
                    +. (p1.Math.x -. p2.Math.x) *. (p1.Math.y +. p2.Math.y))
                   +. (p2.Math.x -. p3.Math.x) *. (p2.Math.y +. p3.Math.y)
                   +. (p3.Math.x -. p0.Math.x) *. (p3.Math.y +. p0.Math.y) in
          let nl = sqrt (nx*.nx +. ny*.ny +. nz*.nz) in
          let (nx, ny, nz) =
            if nl < 1e-300 then (0., 0., 0.)
            else let inv = 1. /. nl in (nx*.inv, ny*.inv, nz*.inv) in
          let e0x = p1.Math.x-.p0.Math.x and e0y = p1.Math.y-.p0.Math.y
          and e0z = p1.Math.z-.p0.Math.z
          and e1x = p2.Math.x-.p1.Math.x and e1y = p2.Math.y-.p1.Math.y
          and e1z = p2.Math.z-.p1.Math.z
          and e2x = p3.Math.x-.p2.Math.x and e2y = p3.Math.y-.p2.Math.y
          and e2z = p3.Math.z-.p2.Math.z
          and e3x = p0.Math.x-.p3.Math.x and e3y = p0.Math.y-.p3.Math.y
          and e3z = p0.Math.z-.p3.Math.z in
          let l0 = sqrt (e0x*.e0x +. e0y*.e0y +. e0z*.e0z)
          and l1 = sqrt (e1x*.e1x +. e1y*.e1y +. e1z*.e1z)
          and l2 = sqrt (e2x*.e2x +. e2y*.e2y +. e2z*.e2z)
          and l3 = sqrt (e3x*.e3x +. e3y*.e3y +. e3z*.e3z) in
          let bends ax ay az bx by bz l =
            (ay*.bz -. az*.by) *. nx +. (az*.bx -. ax*.bz) *. ny
            +. (ax*.by -. ay*.bx) *. nz <= 1e-9 *. l in
          if bends e0x e0y e0z e1x e1y e1z (l0 *. l1)
             || bends e1x e1y e1z e2x e2y e2z (l1 *. l2)
             || bends e2x e2y e2z e3x e3y e3z (l2 *. l3)
             || bends e3x e3y e3z e0x e0y e0z (l3 *. l0)
          then 0
          else begin
            let d02x = p2.Math.x-.p0.Math.x and d02y = p2.Math.y-.p0.Math.y
            and d02z = p2.Math.z-.p0.Math.z
            and d13x = p3.Math.x-.p1.Math.x and d13y = p3.Math.y-.p1.Math.y
            and d13z = p3.Math.z-.p1.Math.z in
            let e = sqrt (d02x*.d02x +. d02y*.d02y +. d02z*.d02z)
                    +. sqrt (d13x*.d13x +. d13y*.d13y +. d13z*.d13z) in
            let cx = d02y *. (p3.Math.z-.p0.Math.z)
                     -. d02z *. (p3.Math.y-.p0.Math.y)
            and cy = d02z *. (p3.Math.x-.p0.Math.x)
                     -. d02x *. (p3.Math.z-.p0.Math.z)
            and cz = d02x *. (p3.Math.y-.p0.Math.y)
                     -. d02y *. (p3.Math.x-.p0.Math.x) in
            if abs_float (e0x*.cx +. e0y*.cy +. e0z*.cz)
               <= 1e-6 *. e *. e *. e
            then 3
            else if d13x*.d13x +. d13y*.d13y +. d13z*.d13z
                    < d02x*.d02x +. d02y*.d02y +. d02z*.d02z
            then 2 else 1
          end
        end
    done
  let open_at verts fidx foff out =
    let counts = Hashtbl.create 1024 in
    let order = ref [] in
    let nf = if Array.length foff = 0 then 0
             else Array.length foff - 1 in
    for f = 0 to nf - 1 do
      let s = foff.(f) and k = foff.(f + 1) - foff.(f) in
      for i = 0 to k - 1 do
        let a = fidx.(s + i) and b = fidx.(s + (i + 1) mod k) in
        let key = if a < b then (a, b) else (b, a) in
        if not (Hashtbl.mem counts key) then order := key :: !order;
        Hashtbl.replace counts key
          (1 + (try Hashtbl.find counts key with Not_found -> 0))
      done
    done;
    match List.find_opt (fun k -> Hashtbl.find counts k <> 2)
            (List.rev !order) with
    | Some (a, b) ->
        let u = verts.(a) and v = verts.(b) in
        out.(0) <- (u.Math.x +. v.Math.x) *. 0.5;
        out.(1) <- (u.Math.y +. v.Math.y) *. 0.5;
        out.(2) <- (u.Math.z +. v.Math.z) *. 0.5;
        true
    | None -> false
  let faces_stats verts fidx foff out_f out_i =
    let nf = if Array.length foff = 0 then 0
             else Array.length foff - 1 in
    let ws = Array.make nf 0 in
    quad_splits verts fidx foff ws;
    let face_convex s k =
      let nx = ref 0. and ny = ref 0. and nz = ref 0. in
      for i = 0 to k - 1 do
        let p = verts.(fidx.(s + i))
        and q = verts.(fidx.(s + (i + 1) mod k)) in
        nx := !nx +. (p.Math.y -. q.Math.y) *. (p.Math.z +. q.Math.z);
        ny := !ny +. (p.Math.z -. q.Math.z) *. (p.Math.x +. q.Math.x);
        nz := !nz +. (p.Math.x -. q.Math.x) *. (p.Math.y +. q.Math.y)
      done;
      let l = sqrt (!nx *. !nx +. !ny *. !ny +. !nz *. !nz) in
      let (nx, ny, nz) =
        if l < 1e-300 then (0., 0., 0.)
        else let inv = 1. /. l in (!nx *. inv, !ny *. inv, !nz *. inv) in
      if k < 2 then (true, k = 1)
      else begin
        let collinear = ref false in
        let b = ref verts.(fidx.(s + 1)) in
        let e2 = ref (Math.sub !b verts.(fidx.(s))) in
        let l2 = ref (Math.len !e2) in
        let result = ref true in
        let i = ref 0 in
        while !i < k && !result do
          let e1 = !e2 and l1 = !l2 in
          let c = verts.(fidx.(s + (!i + 2) mod k)) in
          e2 := Math.sub c !b;
          l2 := Math.len !e2;
          b := c;
          let cr = Math.dot (Math.cross e1 !e2)
                     (Math.v3 nx ny nz) in
          let scale = l1 *. !l2 in
          if cr < -.1e-9 *. scale then result := false
          else begin
            if cr <= 1e-9 *. scale then collinear := true;
            incr i
          end
        done;
        (!result, !collinear)
      end in
    let fan_ok = Array.make nf false in
    let cent_ok = Array.make nf false in
    let tri_ok = ref true in
    for f = 0 to nf - 1 do
      let s = foff.(f) and k = foff.(f + 1) - foff.(f) in
      if k < 3 then tri_ok := false
      else if ws.(f) = 0 && k <> 3 then
        match face_convex s k with
        | (true, false) -> fan_ok.(f) <- true
        | (true, true) -> cent_ok.(f) <- true
        | _ -> tri_ok := false
    done;
    if Array.exists (fun w -> w = 1 || w = 2) ws then begin
      let diag f w =
        let s = foff.(f) in
        let a = fidx.(s + w - 1) and b = fidx.(s + w + 1) in
        (min a b, max a b) in
      let counts = Hashtbl.create 64 in
      Array.iteri (fun f w ->
        if w = 1 || w = 2 then
          let k = diag f w in
          Hashtbl.replace counts k
            (1 + (try Hashtbl.find counts k with Not_found -> 0))) ws;
      let fan = Hashtbl.create 64 in
      for f = 0 to nf - 1 do
        let s = foff.(f) and k = foff.(f + 1) - foff.(f) in
        if ws.(f) = 3 || (k > 4 && fan_ok.(f)) then
          for j = 2 to k - 2 do
            let a = fidx.(s) and b = fidx.(s + j) in
            Hashtbl.replace fan (min a b, max a b) ()
          done
      done;
      let seen = Hashtbl.create 64 in
      Array.iteri (fun f w ->
        if w = 1 || w = 2 then begin
          let k = diag f w in
          if Hashtbl.mem fan k || Hashtbl.mem seen k
          then ws.(f) <- (if w = 1 then 2 else 1)
          else if (try Hashtbl.find counts k with Not_found -> 0) >= 2
          then Hashtbl.replace seen k ()
        end) ws
    end;
    let rf = Array.make 1 0. and ri = Array.make 6 0 in
    report_faces verts fidx foff rf ri;
    out_f.(0) <- rf.(0);
    for i = 0 to 5 do out_i.(i) <- ri.(i) done;
    if !tri_ok then begin
      (* tri volume/area + tri edge counts, tri_idx order;
         convex collinear faces take tri_mesh's centroid fan,
         centroids appended in face order *)
      let cents = ref [] in
      for f = nf - 1 downto 0 do
        if cent_ok.(f) then begin
          let s = foff.(f) and k = foff.(f + 1) - foff.(f) in
          let c = ref Math.zero in
          for j = s to s + k - 1 do
            c := Math.add !c verts.(fidx.(j))
          done;
          cents := Math.mul !c (1. /. float k) :: !cents
        end
      done;
      let nv = Array.length verts in
      let verts = Array.append verts (Array.of_list !cents) in
      let cent_at = ref 0 in
      let cent_id = Array.make nf (-1) in
      for f = 0 to nf - 1 do
        if cent_ok.(f) then (cent_id.(f) <- nv + !cent_at; incr cent_at)
      done;
      let tidx = ref [] in
      for f = nf - 1 downto 0 do
        let s = foff.(f) and k = foff.(f + 1) - foff.(f) in
        let w = if ws.(f) = 3 then 1 else ws.(f) in
        if cent_ok.(f) then
          for t = k - 1 downto 0 do
            tidx := cent_id.(f) :: fidx.(s + t)
                    :: fidx.(s + (t + 1) mod k) :: !tidx
          done
        else if k = 3 then
          tidx := fidx.(s) :: fidx.(s + 1) :: fidx.(s + 2) :: !tidx
        else if w <> 0 then begin
          let c j = fidx.(s + (w - 1 + j) mod 4) in
          tidx := c 0 :: c 1 :: c 2 :: c 0 :: c 2 :: c 3 :: !tidx
        end else
          for t = k - 3 downto 0 do
            tidx := fidx.(s) :: fidx.(s + t + 1)
                    :: fidx.(s + t + 2) :: !tidx
          done
      done;
      let tidx = Array.of_list !tidx in
      let tf = Array.make 2 0. and ti = Array.make 5 0 in
      report_tris verts tidx tf ti;
      out_f.(7) <- tf.(0); out_f.(8) <- tf.(1);
      out_i.(0) <- Array.length tidx / 3;
      out_i.(1) <- ti.(0); out_i.(2) <- ti.(1); out_i.(3) <- ti.(2);
      out_i.(4) <- ti.(3); out_i.(5) <- ti.(4)
    end;
    out_i.(7) <- if !tri_ok then 1 else 0;
    let bb = Array.make 6 0. in
    bbox verts bb;
    for i = 0 to 5 do out_f.(i + 1) <- bb.(i) done;
    out_i.(6) <- if twice_faces verts fidx foff then 1 else 0
  let heat_spread lidx loff lw own_b own_w sb sw hot =
    let nv = Array.length own_b in
    let heat = Array.make 128 0. in
    let share_take base b w =
      let k = ref 3 in
      while !k > 0 && w > sw.(base + !k - 1) do
        sb.(base + !k) <- sb.(base + !k - 1);
        sw.(base + !k) <- sw.(base + !k - 1);
        decr k
      done;
      if w > sw.(base + !k) || !k < 3 then begin
        sb.(base + !k) <- b;
        sw.(base + !k) <- w
      end in
    let spread i =
      let ob = own_b.(i) in
      heat.(ob mod 128) <- own_w.(i);
      let some = ref (Int64.shift_left 1L (min ob 63)) in
      for e = loff.(i) to loff.(i + 1) - 1 do
        let j = lidx.(e) and a = lw.(e) in
        for z = 0 to 3 do
          let b = sb.(4 * j + z) in
          heat.(b mod 128) <- heat.(b mod 128) +. sw.(4 * j + z) *. a;
          some := Int64.logor !some
                    (Int64.shift_left 1L (min b 63))
        done
      done;
      let base = 4 * i in
      let old_b0 = sb.(base) and old_w0 = sw.(base) in
      for z = 0 to 3 do sb.(base + z) <- 0; sw.(base + z) <- 0. done;
      while !some <> 0L do
        let b0 = ref 0 in
        while Int64.logand !some (Int64.shift_left 1L !b0) = 0L
        do incr b0 done;
        some := Int64.logand !some (Int64.sub !some 1L);
        let b = ref !b0 in
        let last = if !b < 63 then !b else 120 in
        while !b <= last do
          let h = heat.(!b mod 128) in
          if h > 0. then begin
            share_take base (min !b 255) h;
            heat.(!b mod 128) <- 0.
          end;
          incr b
        done
      done;
      (* share_even cut 0 *)
      let sum = ref 0. in
      for z = 0 to 3 do
        sw.(base + z) <- max (sw.(base + z) -. 0.) 0.;
        sum := !sum +. sw.(base + z)
      done;
      for z = 0 to 3 do sw.(base + z) <- sw.(base + z) /. !sum done;
      let moved = abs_float (sw.(base) -. old_w0) > 0.001
                  || sb.(base) <> old_b0 in
      hot.(i) <- 0;
      if moved then
        for e = loff.(i) to loff.(i + 1) - 1 do
          hot.(lidx.(e)) <- 1
        done in
    let round = ref 0 in
    while !round < 400 do
      let calm_round = ref true in
      for i = nv - 1 downto 0 do
        let k = if !round mod 2 = 0 then i else nv - i - 1 in
        if hot.(k) <> 0 then begin
          calm_round := false;
          spread k
        end
      done;
      round := if !calm_round then 400 else !round + 1
    done
  let terrain_grid nx ny prm out =
    let sx = prm.(0) and sy = prm.(1) and height = prm.(2)
    and f = prm.(3) and seed = prm.(4)
    and oct = int_of_float prm.(5) and ridged = prm.(6)
    and falloff = prm.(7) and long = prm.(8)
    and fx = prm.(9) and fy = prm.(10) and fr = prm.(11)
    and dip = prm.(12) and zb = prm.(13) in
    let clamp x lo hi = max lo (min hi x) in
    (* render.ml hash3/value_noise verbatim *)
    let hash3 x y z =
      let h = ref (Int64.logxor (Int64.mul (Int64.of_int x) 73856093L)
                     (Int64.logxor (Int64.mul (Int64.of_int y) 19349663L)
                        (Int64.mul (Int64.of_int z) 83492791L))) in
      let mix () =
        h := Int64.logxor !h (Int64.shift_right_logical !h 33) in
      mix (); h := Int64.mul !h 0xff51afd7ed558ccdL; mix ();
      h := Int64.mul !h 0xc4ceb9fe1a85ec53L; mix ();
      float_of_int (Int64.to_int (Int64.logand !h 0xFFFFFFL))
      /. 16777216. in
    let smooth_t t = t *. t *. (3. -. 2. *. t) in
    let value_noise px py pz =
      let xi = floor px and yi = floor py and zi = floor pz in
      let tx = px -. xi and ty = py -. yi and tz = pz -. zi in
      let fx = smooth_t tx and fy = smooth_t ty
      and fz = smooth_t tz in
      let x = int_of_float xi and y = int_of_float yi
      and z = int_of_float zi in
      let c000 = hash3 x y z and c100 = hash3 (x+1) y z in
      let c010 = hash3 x (y+1) z and c110 = hash3 (x+1) (y+1) z in
      let c001 = hash3 x y (z+1) and c101 = hash3 (x+1) y (z+1) in
      let c011 = hash3 x (y+1) (z+1)
      and c111 = hash3 (x+1) (y+1) (z+1) in
      let k1 = c100 -. c000 and k2 = c010 -. c000
      and k3 = c001 -. c000 in
      let k4 = c110 -. c010 -. k1 and k5 = c011 -. c001 -. k2 in
      let k6 = c101 -. c001 -. k1 in
      let k7 = c111 -. c011 -. c101 +. c001 -. k4 in
      let v = c000 +. k1*.fx +. k2*.fy +. k3*.fz +. k4*.fx*.fy
              +. k5*.fy*.fz +. k6*.fz*.fx +. k7*.fx*.fy*.fz in
      (v, 6.*.tx*.(1.-.tx)*.(k1 +. k4*.fy +. k6*.fz +. k7*.fy*.fz),
          6.*.ty*.(1.-.ty)*.(k2 +. k4*.fx +. k5*.fz +. k7*.fx*.fz)) in
    let terrain_h x y z =
      let s = ref 0. and a = ref 0.5 and w = ref 1. in
      let gx = ref 0. and gy = ref 0. in
      let px = ref x and py = ref y in
      for _ = 1 to oct do
        let (n, dnx, dny) = value_noise !px !py z in
        let r = 1. -. abs_float (2. *. n -. 1.) in
        let r = r *. r *. !w in
        w := clamp (r *. 2.) 0. 1.;
        gx := !gx +. dnx *. !a;
        gy := !gy +. dny *. !a;
        s := !s +. !a *. (ridged *. r
          +. (1. -. ridged) *. (2. *. n -. 1.)
             /. (1. +. !gx *. !gx +. !gy *. !gy));
        let qx = !px *. 1.6 -. !py *. 1.2 +. 3.1 in
        py := !px *. 1.2 +. !py *. 1.6 +. 7.7;
        px := qx;
        a := !a *. 0.5
      done;
      !s in
    let smooth_step a b x =
      let t = clamp ((x -. a) /. (b -. a)) 0. 1. in
      t *. t *. (3. -. 2. *. t) in
    let w = nx + 3 in
    let lo = ref 1e300 and hi = ref (-1e300) in
    for k = 0 to w * (ny + 1) - 1 do
      let i = k mod w in
      let ix = if i > nx then (nx + 2 - i) * nx else i in
      let x = sx *. (float_of_int ix /. float_of_int nx -. 0.5) in
      let y = sy *. (float_of_int (k / w) /. float_of_int ny -. 0.5) in
      let h = if i > nx then zb
              else terrain_h (x /. f +. 0.37) (y /. f +. 0.61)
                     (seed *. 3.71 +. 0.5) in
      if i <= nx then begin
        lo := min !lo h; hi := max !hi h
      end;
      out.(k) <- h;
      (* stash x/y in a second pass recomputation below *)
      ignore (x, y)
    done;
    for k = 0 to w * (ny + 1) - 1 do
      let i = k mod w in
      if i <= nx then begin
        let ix = i in
        let x = sx *. (float_of_int ix /. float_of_int nx -. 0.5) in
        let y = sy *. (float_of_int (k / w) /. float_of_int ny -. 0.5) in
        let h = (out.(k) -. !lo) /. max (!hi -. !lo) 1e-9 in
        let h = h *. sqrt h *. height in
        let d = min (sx *. 0.5 -. abs_float x)
                    (sy *. 0.5 -. abs_float y)
                /. max (falloff *. long) 1e-12 in
        let h = h *. smooth_step 0. 1. d in
        let d = sqrt ((x -. fx) ** 2. +. (y -. fy) ** 2.)
                /. max fr 1e-12 in
        let b = dip *. max (1. -. d *. d) 0. in
        out.(k) <- (h +. b) *. smooth_step 1. 2. d -. b
      end
    done
  let weld_join verts eps remap =
    let n = Array.length verts in
    let gh = let h = eps *. 64. in if h > 0. then h else 1. in
    let cap = ref 16 in
    while !cap < n * 2 do cap := !cap * 2 done;
    let mask = !cap - 1 in
    let head = Array.make !cap (-1) in
    let e_next = Array.make (max 1 n) (-1) in
    let order = Array.make (max 1 n) 0 in
    let nv = ref 0 in
    let hash kx ky kz =
      let h = kx * 0x1E3779B97F4A7C15 in
      let h = h lxor (ky * 0x02B2AE3D27D4EB4F) in
      let h = h lxor (kz * 0x165667B19E3779F9) in
      (h lxor (h lsr 29)) land mask in
    let eps2 = eps *. eps and o = eps *. 24. in
    let cell4 = eps *. 4. in
    for i = 0 to n - 1 do
      let p = verts.(i) in
      let qx = (p.Math.x +. (o -. eps)) /. gh in
      let lox = floor qx in
      let kx0 = int_of_float lox in
      let kx1 = if qx -. lox < 0.9 then kx0
        else int_of_float (floor ((p.Math.x +. (o +. eps)) /. gh)) in
      let qy = (p.Math.y +. (o -. eps)) /. gh in
      let loy = floor qy in
      let ky0 = int_of_float loy in
      let ky1 = if qy -. loy < 0.9 then ky0
        else int_of_float (floor ((p.Math.y +. (o +. eps)) /. gh)) in
      let qz = (p.Math.z +. (o -. eps)) /. gh in
      let loz = floor qz in
      let kz0 = int_of_float loz in
      let kz1 = if qz -. loz < 0.9 then kz0
        else int_of_float (floor ((p.Math.z +. (o +. eps)) /. gh)) in
      let one = kx0 = kx1 && ky0 = ky1 && kz0 = kz1 in
      let found = ref (-1) in
      let fcx = ref 0 and fcy = ref 0 and fcz = ref 0 in
      let near kx ky kz =
        let e = ref head.(hash kx ky kz) in
        while !e >= 0 do
          let id = !e in
          e := e_next.(!e);
          let q = verts.(order.(id)) in
          let dx = q.Math.x -. p.Math.x in
          let dy = q.Math.y -. p.Math.y in
          let dz = q.Math.z -. p.Math.z in
          if dx *. dx +. dy *. dy +. dz *. dz <= eps2 then begin
            let cx = int_of_float (floor (q.Math.x /. cell4)) in
            let cy = int_of_float (floor (q.Math.y /. cell4)) in
            let cz = int_of_float (floor (q.Math.z /. cell4)) in
            if !found < 0 || cx < !fcx
               || (cx = !fcx && (cy < !fcy
                   || (cy = !fcy && (cz < !fcz
                       || (cz = !fcz && id < !found))))) then begin
              found := id; fcx := cx; fcy := cy; fcz := cz
            end
          end
        done in
      near kx0 ky0 kz0;
      if not one then
        for i7 = 1 to 7 do
          let cx = if i7 land 1 = 0 then kx0 else kx1 in
          let cy = if i7 land 2 = 0 then ky0 else ky1 in
          let cz = if i7 land 4 = 0 then kz0 else kz1 in
          if (i7 land 1 = 0 || kx0 <> kx1)
             && (i7 land 2 = 0 || ky0 <> ky1)
             && (i7 land 4 = 0 || kz0 <> kz1)
          then near cx cy cz
        done;
      if !found < 0 then begin
        found := !nv;
        order.(!nv) <- i;
        let (ikx, iky, ikz) =
          if one then (kx0, ky0, kz0)
          else (int_of_float (floor ((p.Math.x +. o) /. gh)),
                int_of_float (floor ((p.Math.y +. o) /. gh)),
                int_of_float (floor ((p.Math.z +. o) /. gh))) in
        let at = hash ikx iky ikz in
        e_next.(!nv) <- head.(at);
        head.(at) <- !nv;
        incr nv
      end;
      remap.(i) <- !found
    done;
    Array.init !nv (fun j -> verts.(order.(j)))
end

(* ---------- C backend (src/eval_hot_kernel.c) ---------- *)
module C : KERNEL = struct
  let name = "c"
  let available = true
  external rand01 : float -> float -> float
    = "caml_eval_rand01_bc" "caml_eval_rand01" [@@unboxed] [@@noalloc]
  external radix_ord : int array -> int array -> int -> unit
    = "caml_eval_radix_ord"
  external sort_keys : int array -> unit = "caml_eval_sort_keys"
  external bbox : Math.v3 array -> float array -> unit
    = "caml_eval_bbox"
  external transform : Math.v3 array -> int -> float array
    -> Math.v3 array = "caml_eval_transform"
  external transform_chain : Math.v3 array -> float array
    -> Math.v3 array = "caml_eval_transform_chain"
  external report_faces :
    Math.v3 array -> int array -> int array ->
    float array -> int array -> unit
    = "caml_eval_report_faces_bc" "caml_eval_report_faces"
  external report_tris :
    Math.v3 array -> int array -> float array -> int array -> unit
    = "caml_eval_report_tris"
  external twice_faces : Math.v3 array -> int array -> int array
    -> bool = "caml_eval_twice_faces"
  external quad_splits :
    Math.v3 array -> int array -> int array -> int array -> unit
    = "caml_eval_quad_splits"
  external open_at :
    Math.v3 array -> int array -> int array -> float array -> bool
    = "caml_eval_open_at"
  external faces_stats :
    Math.v3 array -> int array -> int array ->
    float array -> int array -> unit
    = "caml_eval_faces_stats_bc" "caml_eval_faces_stats"
  external terrain_grid : int -> int -> float array -> float array
    -> unit = "caml_eval_terrain_grid_bc" "caml_eval_terrain_grid"
  external heat_spread :
    int array -> int array -> float array -> int array ->
    float array -> int array -> float array -> int array -> unit
    = "caml_eval_heat_spread_bc" "caml_eval_heat_spread"
  external weld_join :
    Math.v3 array -> float -> int array -> Math.v3 array
    = "caml_eval_weld_join"
end

(* ---------- SA backend slot: not implemented yet ----------
   Same KERNEL signature; every op fails loudly.  This is a
   labelled placeholder for the future SA implementation, not
   a working backend and never a silent fallback. *)
module Sa : KERNEL = struct
  let name = "sa"
  let available = false
  let unimplemented op =
    failwith ("eval_kernel: SA backend not implemented yet ("
              ^ op ^ "); use BOB_EVAL_KERNEL=c or =ocaml")
  let rand01 _ _ = unimplemented "rand01"
  let radix_ord _ _ _ = unimplemented "radix_ord"
  let sort_keys _ = unimplemented "sort_keys"
  let bbox _ _ = unimplemented "bbox"
  let transform _ _ _ = unimplemented "transform"
  let transform_chain _ _ = unimplemented "transform_chain"
  let report_faces _ _ _ _ _ = unimplemented "report_faces"
  let report_tris _ _ _ _ = unimplemented "report_tris"
  let twice_faces _ _ _ = unimplemented "twice_faces"
  let quad_splits _ _ _ _ = unimplemented "quad_splits"
  let open_at _ _ _ _ = unimplemented "open_at"
  let faces_stats _ _ _ _ _ = unimplemented "faces_stats"
  let terrain_grid _ _ _ _ = unimplemented "terrain_grid"
  let heat_spread _ _ _ _ _ _ _ _ = unimplemented "heat_spread"
  let weld_join _ _ _ = unimplemented "weld_join"
end

(* ---------- backend selection + dispatch wrappers ---------- *)
let backend : (module KERNEL) =
  match Sys.getenv_opt "BOB_EVAL_KERNEL" with
  | Some "ocaml" -> (module Ocaml : KERNEL)
  | Some "sa" -> (module Sa : KERNEL)
  | Some "c" | None -> (module C : KERNEL)
  | Some other ->
      failwith ("eval_kernel: unknown BOB_EVAL_KERNEL=" ^ other
                ^ " (want c, ocaml or sa)")
let backend_name =
  let module K = (val backend : KERNEL) in K.name
let rand01 =
  let module K = (val backend : KERNEL) in K.rand01
let radix_ord =
  let module K = (val backend : KERNEL) in K.radix_ord
let sort_keys =
  let module K = (val backend : KERNEL) in K.sort_keys
let bbox =
  let module K = (val backend : KERNEL) in K.bbox
let transform =
  let module K = (val backend : KERNEL) in K.transform
let transform_chain =
  let module K = (val backend : KERNEL) in K.transform_chain
let report_faces =
  let module K = (val backend : KERNEL) in K.report_faces
let report_tris =
  let module K = (val backend : KERNEL) in K.report_tris
let twice_faces =
  let module K = (val backend : KERNEL) in K.twice_faces
let quad_splits =
  let module K = (val backend : KERNEL) in K.quad_splits
let open_at =
  let module K = (val backend : KERNEL) in K.open_at
let faces_stats =
  let module K = (val backend : KERNEL) in K.faces_stats
let terrain_grid =
  let module K = (val backend : KERNEL) in K.terrain_grid
let heat_spread =
  let module K = (val backend : KERNEL) in K.heat_spread
let weld_join =
  let module K = (val backend : KERNEL) in K.weld_join
