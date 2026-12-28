(* uv.ml — 1:1 counterpart of upstream bob src/uv.rt (472 lines).
   Image coordinates (UVs) of loaded meshes, and the PNG pictures
   that go on them.

   A part carries its UVs as the triangles they came on: the three
   corners of each, which move along with the part, then the
   (u, v, 1) of each corner, zero where the file gave none. What is
   drawn or exported looks its corners up on those triangles, so
   cuts, bevels and joins leave the picture where it was.

   Mesh.mesh here has no material slot, so the UV soup travels in a
   [uv_mesh] record beside the mesh; [bind] stands for the rig bind
   the original stores with it. Dependencies (csg Grid, lang
   point_tri_dist/lin, export adler/extra/LBASE/DBASE) are inlined. *)

open Math

type img = { w : int; h : int; mutable px : v3 array }
type uv_mesh = { mesh : Mesh.mesh; uv : v3 list; bind : int option }

let get x i = if i >= 0 && i < Array.length x then x.(i) else zero
let getl x i = match List.nth_opt x i with Some v -> v | None -> zero

let three x i = [| getl x i; getl x (i + 1); getl x (i + 2) |]

let corners vs c =
  [| get vs c.(0); get vs c.(1); get vs c.(2) |]

let mix x w =
  add (add (mul x.(0) w.x) (mul x.(1) w.y)) (mul x.(2) w.z)

(* lang::point_tri_dist, copied *)
let point_tri_dist p a b c =
  let ab = sub b a and ac = sub c a and ap = sub p a in
  let d1 = dot ab ap and d2 = dot ac ap in
  if d1 <= 0. && d2 <= 0. then len ap
  else begin
    let bp = sub p b in
    let d3 = dot ab bp and d4 = dot ac bp in
    if d3 >= 0. && d4 <= d3 then len bp
    else begin
      let vc = d1 *. d4 -. d3 *. d2 in
      if vc <= 0. && d1 >= 0. && d3 <= 0. then
        len (sub p (add a (mul ab (d1 /. (d1 -. d3)))))
      else begin
        let cp = sub p c in
        let d5 = dot ab cp and d6 = dot ac cp in
        if d6 >= 0. && d5 <= d6 then len cp
        else begin
          let vb = d5 *. d2 -. d1 *. d6 in
          if vb <= 0. && d2 >= 0. && d6 <= 0. then
            len (sub p (add a (mul ac (d2 /. (d2 -. d6)))))
          else begin
            let va = d3 *. d6 -. d5 *. d4 in
            if va <= 0. && d4 -. d3 >= 0. && d5 -. d6 >= 0. then
              len (sub p (add b (mul (sub c b)
                                    ((d4 -. d3) /. ((d4 -. d3) +. (d5 -. d6))))))
            else begin
              let denom = 1. /. (va +. vb +. vc) in
              len (sub p (add (add a (mul ab (vb *. denom)))
                            (mul ac (vc *. denom))))
            end
          end
        end
      end
    end
  end

(* lang::lin, copied *)
let lin c =
  let f x = if x <= 0.04045 then x /. 12.92
            else ((x +. 0.055) /. 1.055) ** 2.4 in
  v3 (f c.x) (f c.y) (f c.z)

(* ---- near-triangle lookup (csg Grid inlined as expanding-pad scan;
        same nearest-triangle result) ---- *)

type near = { s : v3 list; mutable eps : float; mutable size : float }

let near_start nr =
  let mn = ref (v3 1e300 1e300 1e300) and mx = ref (v3 (-1e300) (-1e300) (-1e300)) in
  let i = ref 0 in
  while !i < List.length nr.s do
    let p = three nr.s !i in
    Array.iter (fun q -> mn := vmin !mn q; mx := vmax !mx q) p;
    i := !i + 6
  done;
  nr.size <- len (sub !mx !mn);
  nr.eps <- max (nr.size *. 2e-6) 1e-300

let near_on nr j q =
  let p = three nr.s j in
  let e = sub p.(1) p.(0) and f = sub p.(2) p.(0) and d = sub q p.(0) in
  let m = cross e f in
  let m = mul m (1. /. max (len2 m) 1e-300) in
  let v = dot (cross d f) m and w = dot (cross e d) m in
  mix (three nr.s (j + 3)) (v3 (1. -. v -. w) v w)

let near_at nr q =
  if nr.eps = 0. then near_start nr;
  let pad = ref nr.eps and best = ref (1e300, 0) in
  while fst !best > !pad && !pad < 1e300 do
    let j = ref 0 in
    while !j < List.length nr.s do
      let p = three nr.s !j in
      (* grid query: triangle box within pad of q *)
      let mn = vmin p.(0) (vmin p.(1) p.(2)) in
      let mx = vmax p.(0) (vmax p.(1) p.(2)) in
      if q.x >= mn.x -. !pad && q.x <= mx.x +. !pad
         && q.y >= mn.y -. !pad && q.y <= mx.y +. !pad
         && q.z >= mn.z -. !pad && q.z <= mx.z +. !pad then begin
        let d = point_tri_dist q p.(0) p.(1) p.(2) in
        if d < fst !best then best := (d, !j)
      end;
      j := !j + 6
    done;
    pad := !pad *. 4.
  done;
  snd !best

(* Adds the (u,v) of the corners at [out] (a 3-corner array) to the
   accumulator; gives the place in [s] they were found at. *)
let near_look nr corners3 acc =
  let mid = mix corners3 (v3 (1. /. 3.) (1. /. 3.) (1. /. 3.)) in
  let j = near_at nr mid in
  let t = near_on nr j mid in
  Array.iter (fun q ->
    (* seen from just inside, a seam corner is on the right side *)
    let i = near_at nr (lerp q mid 0.02) in
    let o = near_on nr i q and far = near_on nr j q in
    let o = if len2 (sub o far) > len2 (sub far t) *. 4. +. 1e-18
            then far else o in
    let k = 1e7 in
    acc := v3 (Float.round (o.x *. k) /. k)
             (Float.round (o.y *. k) /. k) o.z :: !acc) corners3;
  j

let same_tri s j out3 =
  let ok = ref true in
  for i = 0 to 2 do
    if getl s (j + i) <> out3.(i) then ok := false
  done;
  !ok

(* Adds the part's triangles to [acc] (reversed) as the UV soup has them. *)
let soup_into m acc =
  let s = m.uv in
  let vs, ts = Mesh.tri_mesh m.mesh in
  let nr = { s; eps = 0.; size = 0. } in
  let j = ref 0 in
  List.iter (fun (a, b, c) ->
    let c3 = corners vs [| a; b; c |] in
    Array.iter (fun q -> acc := q :: !acc) c3;
    if s = [] || same_tri s !j c3 then begin
      let t = three s (!j + 3) in
      Array.iter (fun q -> acc := q :: !acc) t
    end else
      j := near_look nr c3 acc;
    j := !j + 6) ts

let soup m =
  let acc = ref [] in soup_into m acc; List.rev !acc

(* Before the part's points move: UVs on its triangles as they are,
   corner numbers in place of the points. *)
let hold m =
  if m.uv = [] then m
  else begin
    let out = soup m in
    let _, ts = Mesh.tri_mesh m.mesh in
    let ts = Array.of_list ts in
    let out = List.mapi (fun i p ->
      if i mod 6 < 3 then begin
        let (a, b, c) = ts.(i / 6) in
        let idx = [| a; b; c |].(i mod 3) in
        let f = float_of_int idx in v3 f f f
      end else p) out in
    { m with uv = out; bind = None }
  end

(* After [hold]: UVs to where the points are now. *)
let drape m b =
  if m.uv <> [] then begin
    let vs, _ = Mesh.tri_mesh m.mesh in
    let out = List.mapi (fun i p ->
      if i mod 6 < 3 then get vs (int_of_float p.x) else p) m.uv in
    { m with uv = out; bind = b }
  end else if b = None then m
  else { m with uv = []; bind = b }

(* (u,v,1) of each corner of each triangle; empty without UVs. *)
let uvs m =
  if m.uv = [] then []
  else begin
    let all = soup m in
    List.filteri (fun i _ -> i mod 6 > 2) all
  end

(* Takes the UVs of [b], about to join the part. *)
let uv_with m b =
  if m.uv <> [] || b.uv <> [] then begin
    let acc = ref [] in
    soup_into m acc;
    soup_into b acc;
    { m with uv = List.rev !acc; bind = None }
  end else m

(* Triangles of face [f] with points and the UVs [g] gives of
   [vt]. Upstream 1.3.2 uv::face: warped quad cut as tri_mesh
   cuts it (quad_split 2 rotates the fan by one corner). *)
let face m f g vt acc =
  let ok = List.length f = List.length g
           && List.for_all (fun i -> i < List.length vt) g in
  let from =
    if List.length f = 4 && Mesh.quad_split m f = 2 then 1 else 0 in
  let n = max 0 (List.length f - 2) * 6 in
  for i = 0 to n - 1 do
    let c0 = if i mod 3 = 0 then 0 else i / 6 + i mod 3 in
    let c = if List.length f = 4 then (c0 + from) land 3 else c0 in
    acc := (if i mod 6 < 3 then getl (Array.to_list m.Mesh.verts)
              (List.nth f c)
            else if ok then getl vt (List.nth g c)
            else zero) :: !acc
  done

(* ---------------------------------------------------------------- PNG *)

let byte b i = if i >= 0 && i < Bytes.length b then Char.code (Bytes.get b i) else 0
let bytela b i = if i >= 0 && i < Array.length b then b.(i) else 0

let be b i =
  let n = ref 0 in
  for k = 0 to 3 do n := !n * 256 + byte b (i + k) done;
  !n

let bits b i n =
  let v = ref 0 and k = ref n in
  while !k > 0 do
    decr k;
    let at = !i + !k in
    v := !v * 2 + (byte b (at / 8) lsr (at mod 8) land 1)
  done;
  i := !i + n;
  !v

let code lens out =
  for l = 0 to 15 do
    let cnt = ref 0 in
    Array.iter (fun x -> if x = l && l > 0 then incr cnt) lens;
    out := !cnt :: !out
  done;
  for l = 1 to 15 do
    Array.iteri (fun i x -> if x = l then out := i :: !out) lens
  done

let pick x i = if i >= 0 && i < Array.length x then x.(i) else 999

let symbol c at b i =
  let code_ = ref 0 and first = ref 0 and from = ref (at + 16) in
  let result = ref 999 in
  let l = ref at in
  while !result = 999 && !l < at + 16 do
    let n = pick c !l in
    if !code_ < !first + n then
      result := pick c (!from + !code_ - !first)
    else begin
      from := !from + n;
      first := (!first + n) * 2;
      code_ := !code_ * 2 + bits b i 1;
      incr l
    end
  done;
  !result

let lbase = [|3;4;5;6;7;8;9;10;11;13;15;17;19;23;27;31;35;43;51;59;67;83;99;115;131;163;195;227;258|]
let dbase = [|1;2;3;4;5;7;9;13;17;25;33;49;65;97;129;193;257;385;513;769;1025;1537;2049;3073;4097;6145;8193;12289;16385;24577|]

let extra i per =
  if per > 2 && i > 27 then 0 else max (min i 29 / max per 2) 1 - 1

let adler data =
  let a = ref 1 and b = ref 0 in
  Array.iter (fun x ->
    a := (!a + x) mod 65521;
    b := (!b + !a) mod 65521) data;
  (!b lsl 16) lor !a

(* Unpacks [size] bytes of zlib data (RFC 1950, 1951). *)
let inflate b size =
  let out = ref [] and out_len = ref 0 in
  let push v = out := v :: !out; incr out_len in
  let out_arr () = Array.of_list (List.rev !out) in
  let i = ref 16 in
  let more () = !out_len < size && !i / 8 <= Bytes.length b in
  while more () do
    let kind = bits b i 3 / 2 in
    if kind = 0 then begin
      i := (!i + 7) / 8 * 8;
      let n = bits b i 32 land 65535 in
      for _ = 1 to n do push (bits b i 8 land 255) done
    end else begin
      let nl = ref 288 and all = ref 320 in
      let lens = ref [] in
      if kind = 1 then begin
        while List.length !lens < !all do
          let k = List.length !lens in
          lens := (if k < 144 then 8 else if k < 256 then 9
                   else if k < 280 then 7 else if k < 288 then 8 else 5)
                  :: !lens
        done;
        lens := List.rev !lens
      end else begin
        nl := bits b i 5 + 257;
        all := bits b i 5 + 1 + !nl;
        let n = bits b i 4 + 4 in
        let order = [3;17;15;13;11;9;7;5;4;6;8;10;12;14;16;18;0;1;2] in
        (* order is the inverse permutation: lens.(j) is the field
           at position order.(j) in the stream *)
        let tmp = Array.of_list (List.map (fun k ->
          if k < n then begin
            let j = ref (!i + k * 3) in bits b j 3 land 7
          end else 0) order) in
        i := !i + n * 3;
        let c = ref [] in
        code tmp c;
        let c = Array.of_list (List.rev !c) in
        let acc = ref [] and acc_len = ref 0 in
        while !acc_len < !all do
          let s = symbol c 0 b i in
          let n = if s < 16 then 1
                  else if s = 16 then bits b i 2 + 3
                  else if s = 17 then bits b i 3 + 3
                  else bits b i 7 + 11 in
          let v = if s < 16 then s land 15
                  else if s = 16 then (match !acc with x :: _ -> x | [] -> 0)
                  else 0 in
          for _ = 1 to n do acc := v :: !acc; incr acc_len done
        done;
        lens := List.rev !acc
      end;
      let lens_a = Array.of_list !lens in
      let c = ref [] in
      code (Array.sub lens_a 0 (min !nl (Array.length lens_a))) c;
      let c1 = List.rev !c in
      let far = List.length c1 in
      let c2 = ref [] in
      let rest = if !all > !nl && Array.length lens_a > !nl
                 then Array.sub lens_a !nl
                        (min (!all - !nl) (Array.length lens_a - !nl))
                 else [||] in
      code rest c2;
      let c = Array.of_list (c1 @ List.rev !c2) in
      let stop = ref false in
      while more () && not !stop do
        let s = symbol c 0 b i in
        if s < 256 then push (s land 255)
        else if s = 256 || s > 285 then stop := true
        else begin
          let n = bytela lbase (s - 257) + bits b i (extra (s - 257) 4) in
          let s2 = symbol c far b i in
          let back = (if s2 < Array.length dbase then dbase.(s2) else 999)
                     + bits b i (extra s2 2) in
          let cur = out_arr () in
          let cur = ref cur in
          for _ = 1 to n do
            let idx = Array.length !cur - back in
            let v = bytela !cur idx land 255 in
            push v;
            cur := Array.append !cur [| v |]
          done
        end
      done
    end
  done;
  out_arr ()

let rgb x at k =
  let c i = float_of_int (bytela x (at + k * i)) /. 255. in
  v3 (c 0) (c 1) (c 2)

let unfilter d row bpp =
  for i = 0 to Array.length d - 1 do
    let x = i mod row in
    if x <> 0 then begin
      let left = if x > bpp then bpp else Array.length d + row in
      let f = bytela d (i - x) in
      let a = bytela d (i - left) in
      let u = bytela d (i - row) in
      let c = bytela d (i - row - left) in
      let p = abs (u - c) and q = abs (a - c) and s = abs (a + u - c * 2) in
      let v = if f = 0 then 0 else if f = 1 then a else if f = 2 then u
              else if f = 3 then (a + u) / 2
              else if p <= q && p <= s then a
              else if q <= s then u else c in
      d.(i) <- (bytela d i + v) land 255
    end
  done

(* PNG of 8/16 bits a channel, not interlaced, without alpha. *)
let decode_png b srgb =
  let w = be b 16 and h = be b 20 and kind = byte b 25 in
  let size = byte b 24 / 8 in
  let ch = bytela [|1;0;3;1;2;0;4|] kind in
  let bpp = ch * size in
  let row = w * bpp + 1 in
  let z = Buffer.create 1024 and pal = ref 0 and i = ref 8 in
  while !i < Bytes.length b do
    let n = be b !i and tag = be b (!i + 4) in
    i := !i + 8;
    if tag = 0x49444154 then begin
      for k = 0 to min n (Bytes.length b) - 1 do
        Buffer.add_char z (Char.chr (byte b (!i + k) land 255))
      done
    end else if tag = 0x504c5445 then pal := !i;
    i := !i + n + 4
  done;
  let z = Bytes.of_string (Buffer.contents z) in
  let d = inflate z (row * h) in
  let px = ref [] in
  if bpp > 0 && byte b 24 = size * 8 && size < 3 && byte b 28 = 0
     && w > 0 && h > 0 && Array.length d = row * h
     && adler d = be z (Bytes.length z - 4) then begin
    unfilter d row bpp;
    let k = if ch < 3 then 0 else size in
    let barr = Array.init (Bytes.length b) (byte b) in
    for i = 0 to w * h - 1 do
      let at = row * (i / w) + 1 + (i mod w) * bpp in
      let c = if kind = 3 then rgb barr (!pal + bytela d at * 3) 1
              else rgb d at k in
      px := (if srgb then lin c else c) :: !px
    done
  end;
  match !px with
  | [] -> None
  | _ -> Some (w, h, Array.of_list (List.rev !px))

(* ---- mip chain / lookup ---- *)

let smaller (at, w, h) = (at + w * h, max (w / 2) 1, max (h / 2) 1)

let pixel im (at, w, h) x y =
  let xi = int_of_float x and yi = int_of_float y in
  let xm = ((xi mod w) + w) mod w and ym = ((yi mod h) + h) mod h in
  let i = at + ym * w + xm in
  get im.px (min i (Array.length im.px - 1))

let around im at u v =
  let (_, aw, ah) = at in
  let w = float_of_int aw and h = float_of_int ah in
  let x = (u -. Float.floor u) *. w +. w -. 0.5 in
  let y = (Float.floor v +. 1. -. v) *. h +. h -. 0.5 in
  let s = x -. Float.floor x in
  lerp (lerp (pixel im at x y) (pixel im at (x +. 1.) y) s)
       (lerp (pixel im at x (y +. 1.)) (pixel im at (x +. 1.) (y +. 1.)) s)
       (y -. Float.floor y)

let shrink im =
  let from = ref (0, im.w, im.h) in
  while (let (_, w, h) = !from in max w h) > 1 do
    let to_ = smaller !from in
    let (_, tw, th) = to_ in
    let added = Array.init (tw * th) (fun i ->
      around im !from
        ((float_of_int (i mod tw) +. 0.5) /. float_of_int tw)
        (-. ((float_of_int (i / tw) +. 0.5) /. float_of_int th))) in
    im.px <- Array.append im.px added;
    from := to_
  done

let sheet im uv off =
  let w = float_of_int im.w and h = float_of_int im.h in
  let u = uv.(0).x +. dot off uv.(1) /. w in
  let v = uv.(0).y +. dot off uv.(2) /. h in
  let n = ref (uv.(0).z *. max w h) in
  let at = ref (0, im.w, im.h) in
  while !n >= 2. && (let (a, _, _) = !at in a) < Array.length im.px do
    at := smaller !at;
    n := !n *. 0.5
  done;
  lerp (around im !at u v) (around im (smaller !at) u v)
    (max (!n -. 1.) 0.)
