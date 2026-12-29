(* read.ml — counterpart of upstream bob src/read.rt (960 lines).
   Copied: Loaded with budget guard and unique part names, JSON
   value-span scanner, glTF/GLB (accessors, node transforms,
   strip/fan/triangle modes, material factors, base64 buffers),
   zip + inflate (fixed/dynamic Huffman), 3MF (objects, components,
   build items, transforms, unit), binary STL, PLY ascii/binary
   LE/BE with property table, OFF, plus OBJ and ASCII STL beside
   them. Every number is bounds-checked; a small file cannot ask
   for unbounded work. Material colour is returned beside parts
   (this tree's Mesh has no material field yet). *)

open Math

type part = {
  name : string;
  mesh : Mesh.mesh;
  (* OBJ vt / glTF TEXCOORD_0 per face corner, aligned with
     mesh.faces, v up (glTF v flipped on load); [] none *)
  uv : (float * float) list list;
  color : v3;
  (* upstream 1.3.3 COLOR_0 shades: 2..64 colour splits of
     this part for load(parts=true), name_colorN in order;
     [] when one colour, more than 64, or no vertex colours.
     Each shade's color is material colour * its colour. *)
  shades : part list;
  alpha : float;
  mat_name : string;
  metallic : float;
  roughness : float;
  emissive : v3;
}

type loaded = {
  path : string;
  parts : part list;
  unit : string;
  bad : bool;
  why : string;
}

let no = max_int

let byte b i =
  if i >= 0 && i < String.length b then Char.code b.[i] else 0

let raw b i n big =
  let v = ref 0 in
  for k = 0 to n - 1 do
    v := (!v lsl 8)
         lor byte b (i + if big then k else n - k - 1)
  done;
  !v

let word b i = raw b i 4 false

let text_of b i n =
  if i < 0 || i >= String.length b then ""
  else String.sub b i (min n (String.length b - i))

let sizes = [|1;1;2;2;4;4;4;8|]

let number b i t big =
  let n = sizes.(t land 7) in
  let v = raw b i n big in
  match t land 7 with
  | 6 -> Int32.float_of_bits (Int32.of_int v)
  | 7 ->
    let lo = raw b i 4 big and hi = raw b (i + 4) 4 big in
    let bits =
      if big then Int64.logor (Int64.shift_left (Int64.of_int lo) 32)
                  (Int64.of_int hi)
      else Int64.logor (Int64.shift_left (Int64.of_int hi) 32)
             (Int64.of_int lo) in
    Int64.float_of_bits bits
  | 0 | 2 | 4 ->
    let top = 1 lsl (n * 8 - 1) in
    if v >= top then float_of_int (v - 2 * top) else float_of_int v
  | _ -> float_of_int v

let index_of x =
  if x >= 0. && Float.is_finite x
  then min (int_of_float x) (no lsr 32) else max_int

(* budget-guarded accumulator, upstream Loaded *)
type acc = {
  mutable parts : part list;  (* reversed *)
  mutable nparts : int;
  names : (string, unit) Hashtbl.t;
  mutable unit : string;
  mutable bad : bool;
  mutable why : string;
  mutable left : int;
}

let make_acc () =
  { parts = []; nparts = 0; names = Hashtbl.create 64;
    unit = ""; bad = false; why = ""; left = 1 lsl 28 }

let go a n =
  a.bad <- a.bad || n > a.left;
  if not a.bad then a.left <- a.left - n;
  not a.bad

let add_part (a : acc) p =
  if (p.mesh : Mesh.mesh).Mesh.faces = [] then ()
  else begin
    let name = if p.name = "" then "part" else p.name in
    let s = ref name and k = ref a.nparts in
    while go a (a.nparts
                + (Array.length p.mesh.Mesh.verts
                   + List.length p.mesh.Mesh.faces) * 32)
          && Hashtbl.mem a.names !s do
      s := Printf.sprintf "%s_%d" name !k;
      k := !k * 3 + 1
    done;
    if not a.bad then begin
      Hashtbl.replace a.names !s ();
      a.nparts <- a.nparts + 1;
      a.parts <- { p with name = !s } :: a.parts
    end
  end

let plain_part name mesh =
  { name; mesh; uv = []; color = v3 0.8 0.8 0.8; shades = [];
    alpha = 1.; mat_name = "";
    metallic = 0.; roughness = 0.5; emissive = zero }

let mesh_of (loaded : loaded) name =
  List.fold_left (fun (out : Mesh.mesh) p ->
    if name = "" || p.name = name then
      if out.Mesh.faces = [] then p.mesh else Mesh.append out p.mesh
    else out) Mesh.empty loaded.parts

(* ---- inflate (upstream uv.rt) ---- *)

type bits = { data : string; mutable pos : int; mutable acc : int;
              mutable n : int }

let get_bits b count =
  while b.n < count do
    b.acc <- b.acc lor (byte b.data b.pos lsl b.n);
    b.pos <- b.pos + 1;
    b.n <- b.n + 8
  done;
  let v = b.acc land ((1 lsl count) - 1) in
  b.acc <- b.acc lsr count;
  b.n <- b.n - count;
  v

let rev_bits code len =
  let r = ref 0 in
  for i = 0 to len - 1 do
    if code land (1 lsl i) <> 0 then r := !r lor (1 lsl (len - 1 - i))
  done;
  !r

(* canonical Huffman decode table: (length, code) -> symbol *)
let huff lengths =
  let max_len = Array.fold_left max 0 lengths in
  let bl_count = Array.make (max_len + 1) 0 in
  Array.iter (fun l -> if l > 0 then bl_count.(l) <- bl_count.(l) + 1)
    lengths;
  let next = Array.make (max_len + 1) 0 in
  let code = ref 0 in
  for i = 1 to max_len do
    code := (!code + bl_count.(i - 1)) lsl 1;
    next.(i) <- !code
  done;
  let tbl = Hashtbl.create 512 in
  Array.iteri (fun sym l ->
    if l > 0 then begin
      Hashtbl.replace tbl (l, rev_bits next.(l) l) sym;
      next.(l) <- next.(l) + 1
    end) lengths;
  (tbl, max_len)

let huff_decode b (tbl, max_len) =
  let code = ref 0 and len = ref 0 in
  let rec go () =
    code := !code lor (get_bits b 1 lsl !len);
    incr len;
    match Hashtbl.find_opt tbl (!len, !code) with
    | Some sym -> sym
    | None -> if !len >= max_len then -1 else go () in
  go ()

let lbase = [|3;4;5;6;7;8;9;10;11;13;15;17;19;23;27;31;35;43;51;59;67;83;99;115;131;163;195;227;258|]
let lextra = [|0;0;0;0;0;0;0;0;1;1;1;1;2;2;2;2;3;3;3;3;4;4;4;4;5;5;5;5;0|]
let dbase = [|1;2;3;4;5;7;9;13;17;25;33;49;65;97;129;193;257;385;513;769;1025;1537;2049;3073;4097;6145;8193;12289;16385;24577|]
let dextra = [|0;0;0;0;1;1;2;2;3;3;4;4;5;5;6;6;7;7;8;8;9;9;10;10;11;11;12;12;13;13|]

let inflate data expected =
  let b = { data; pos = 0; acc = 0; n = 0 } in
  let out = Buffer.create (max 64 expected) in
  let ok = ref true in
  let rec block () =
    if b.pos > String.length data + 8 then ok := false;
    let final = get_bits b 1 in
    let kind = get_bits b 2 in
    (match kind with
     | 0 ->
       b.acc <- 0; b.n <- 0;
       let len = byte data b.pos lor (byte data (b.pos + 1) lsl 8) in
       b.pos <- b.pos + 4;
       if Buffer.length out + len > expected + 258
       then ok := false
       else for i = 0 to len - 1 do
         Buffer.add_char out (Char.chr (byte data (b.pos + i)))
       done;
       b.pos <- b.pos + len
     | 1 | 2 ->
       let lit_len, dist_len =
         if kind = 1 then
           (Array.init 288 (fun i ->
              if i < 144 then 8 else if i < 256 then 9
              else if i < 280 then 7 else 8),
            Array.make 32 5)
         else begin
           let hlit = get_bits b 5 + 257 in
           let hdist = get_bits b 5 + 1 in
           let hclen = get_bits b 4 + 4 in
           let order = [|16;17;18;0;8;7;9;6;10;5;11;4;12;3;13;2;14;1;15|] in
           let cl = Array.make 19 0 in
           for i = 0 to hclen - 1 do cl.(order.(i)) <- get_bits b 3 done;
           let ct = huff cl in
           let lens = Array.make (hlit + hdist) 0 in
           let i = ref 0 in
           while !i < hlit + hdist && !ok do
             let sym = huff_decode b ct in
             if sym < 16 then begin lens.(!i) <- sym; incr i end
             else if sym = 16 then begin
               let rep = 3 + get_bits b 2 in
               let v = if !i > 0 then lens.(!i - 1) else 0 in
               for _ = 1 to rep do
                 if !i < hlit + hdist then (lens.(!i) <- v; incr i)
               done
             end else if sym = 17 then begin
               let rep = 3 + get_bits b 3 in
               i := min (hlit + hdist) (!i + rep)
             end else if sym = 18 then begin
               let rep = 11 + get_bits b 7 in
               i := min (hlit + hdist) (!i + rep)
             end else ok := false
           done;
           (Array.sub lens 0 hlit, Array.sub lens hlit hdist)
         end in
       let lt = huff lit_len and dt = huff dist_len in
       let rec syms () =
         let sym = huff_decode b lt in
         if sym < 0 then ok := false
         else if sym < 256 then begin
           Buffer.add_char out (Char.chr sym);
           if Buffer.length out <= expected + 258 then syms ()
           else ok := false
         end else if sym > 256 then begin
           let li = sym - 257 in
           if li > 28 then ok := false
           else begin
             let len = lbase.(li) + get_bits b lextra.(li) in
             let dsym = huff_decode b dt in
             if dsym < 0 || dsym > 29 then ok := false
             else begin
               let dist = dbase.(dsym) + get_bits b dextra.(dsym) in
               let start = Buffer.length out - dist in
               if start < 0 then ok := false
               else begin
                 for i = 0 to len - 1 do
                   Buffer.add_char out (Buffer.nth out (start + i))
                 done;
                 if Buffer.length out <= expected + 258
                 then syms () else ok := false
               end
             end
           end
         end in
       syms ()
     | _ -> ok := false);
    if final = 0 && !ok then block () in
  block ();
  if !ok then Buffer.contents out else ""

(* ---- JSON span scanner (upstream) ---- *)

type json = {
  s : string;
  t : (int * int * int) array;  (* start, end, index after subtree *)
  bad : bool;
}

let keys =
  [| "accessors"; "bufferViews"; "nodes"; "meshes"; "materials";
     "scenes"; "extensionsRequired"; "buffers"; "uri"; "bufferView";
     "buffer"; "componentType"; "count"; "byteStride"; "byteOffset";
     "normalized"; "pbrMetallicRoughness"; "extensions"; "name";
     "baseColorFactor"; "emissiveFactor"; "metallicFactor";
     "roughnessFactor"; "emissiveStrength"; "transmissionFactor";
     "ior"; "clearcoatFactor"; "POSITION"; "indices"; "mode";
     "translation"; "rotation"; "scale"; "matrix"; "primitives";
     "material"; "scene"; "mesh"; "attributes"; "children";
     "TEXCOORD_0"; "COLOR_0"; "type" |]

let key_index w =
  let rec go i = if i >= Array.length keys then -1
    else if keys.(i) = w then i else go (i + 1) in
  go 0

let snd3 (_, _, c) = c

let json_new s =
  let cap = ref 1024 in
  let toks = ref (Array.make !cap (0, 0, 0)) in
  let cnt = ref 0 in
  let push tok =
    if !cnt = !cap then begin
      let bigger = Array.make (!cap * 2) (0, 0, 0) in
      Array.blit !toks 0 bigger 0 !cnt;
      toks := bigger; cap := !cap * 2
    end;
    !toks.(!cnt) <- tok; incr cnt in
  let open_ = ref [] in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let from = !i in
    let c = s.[!i] in
    incr i;
    match c with
    | '{' | '[' ->
      open_ := !cnt :: !open_;
      push (from, !i, 0)
    | '}' | ']' ->
      (match !open_ with
       | o :: rest ->
         open_ := rest;
         let (a, _, _) = !toks.(o) in
         !toks.(o) <- (a, !i, !cnt)
       | [] -> ())
    | '"' ->
      while !i < n && s.[!i] <> '"' do
        i := !i + if s.[!i] = '\\' then 2 else 1
      done;
      push (from + 1, !i, !cnt + 1);
      incr i
    | ':' | ',' -> ()
    | c when Char.code c <= 32 -> ()
    | _ ->
      while !i < n && (match s.[!i] with
        | ':' | ',' | '}' | ']' -> false
        | c -> Char.code c > 32) do incr i done;
      push (from, !i, !cnt + 1)
  done;
  { s; t = Array.sub !toks 0 !cnt; bad = !open_ <> [] || !cnt = 0 }

let json_text j v =
  if v < 0 || v >= Array.length j.t then ""
  else
    let a, b, _ = j.t.(v) in
    if a >= 0 && b >= a && b <= String.length j.s
    then String.sub j.s a (b - a) else ""

let json_items j v most =
  if v < 0 || v >= Array.length j.t then []
  else
    let txt = json_text j v in
    if txt = "" || (txt.[0] <> '[' && txt.[0] <> '{') then []
    else
      let _, _, stop = j.t.(v) in
      let out = ref [] and i = ref (v + 1) in
      while !i < stop && List.length !out < most do
        out := !i :: !out;
        let _, _, nxt = j.t.(!i) in
        i := max nxt (!i + 1)
      done;
      List.rev !out

let json_get j o key =
  let items = json_items j o 128 in
  let rec go = function
    | k :: v :: _ when key_index (json_text j k) = key -> v
    | _ :: _ :: tl -> go tl
    | _ -> no in
  go items

let json_list j o key = json_items j (json_get j o key) no

let json_num j v default =
  match float_of_string_opt (json_text j v) with
  | Some x when Float.is_finite x -> x
  | _ -> default

let json_real j o key default = json_num j (json_get j o key) default

let json_int j o key =
  let x = json_real j o key (-1.) in
  if x < 0. then no else int_of_float x

let json_nums j o key default =
  let items = json_items j (json_get j o key) 4 in
  let x i = json_num j
    (match List.nth_opt items i with Some v -> v | None -> no) default in
  (v3 (x 0) (x 1) (x 2), x 3)

let json_name j o key =
  let s = json_text j (json_get j o key) in
  let buf = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    if s.[!i] = '\\' && !i + 1 < String.length s then begin
      let c = s.[!i + 1] in
      if c = 'u' && !i + 5 < String.length s then begin
        let hex = String.sub s (!i + 2) 4 in
        (match int_of_string_opt ("0x" ^ hex) with
         | Some n ->
           let n =
             if n >= 0xd800 && n < 0xdc00
                && !i + 11 < String.length s
                && s.[!i + 6] = '\\' && s.[!i + 7] = 'u'
             then (match int_of_string_opt
                     ("0x" ^ String.sub s (!i + 8) 4) with
                   | Some m when m >= 0xdc00 && m < 0xe000 ->
                     i := !i + 6;
                     0x10000 + ((n - 0xd800) lsl 10) + (m - 0xdc00)
                   | _ -> 0xfffd)
             else if n >= 0xd800 && n < 0xe000 then 0xfffd
             else n in
           if n < 128 then Buffer.add_char buf (Char.chr n)
           else if n < 2048 then begin
             Buffer.add_char buf (Char.chr (0xc0 lor (n lsr 6)));
             Buffer.add_char buf (Char.chr (0x80 lor (n land 63)))
           end else if n < 65536 then begin
             Buffer.add_char buf (Char.chr (0xe0 lor (n lsr 12)));
             Buffer.add_char buf
               (Char.chr (0x80 lor ((n lsr 6) land 63)));
             Buffer.add_char buf (Char.chr (0x80 lor (n land 63)))
           end else begin
             Buffer.add_char buf (Char.chr (0xf0 lor (n lsr 18)));
             Buffer.add_char buf
               (Char.chr (0x80 lor ((n lsr 12) land 63)));
             Buffer.add_char buf
               (Char.chr (0x80 lor ((n lsr 6) land 63)));
             Buffer.add_char buf (Char.chr (0x80 lor (n land 63)))
           end
         | None -> Buffer.add_char buf '_');
        i := !i + 6
      end else begin
        Buffer.add_char buf
          (match c with 'n' -> '\n' | 't' -> '\t' | c -> c);
        i := !i + 2
      end
    end else begin
      Buffer.add_char buf s.[!i];
      incr i
    end
  done;
  Buffer.contents buf

(* ---- glTF ---- *)

let gltf_text b =
  let glb = String.length b >= 4 && String.sub b 0 4 = "glTF" in
  if glb then
    let n = word b 12 in
    (text_of b 20 n,
     if n + 28 < String.length b
     then String.sub b (n + 28) (String.length b - n - 28) else "")
  else (b, "")

let base64 s =
  let start = match String.index_opt s ',' with
    | Some i -> i + 1 | None -> 0 in
  let out = Buffer.create 256 in
  let v = ref 0 and n = ref 0 in
  for i = start to String.length s - 1 do
    let c = s.[i] in
    let k = match c with
      | 'A'..'Z' -> Char.code c - Char.code 'A'
      | 'a'..'z' -> Char.code c - Char.code 'a' + 26
      | '0'..'9' -> Char.code c - Char.code '0' + 52
      | '+' -> 62
      | '/' -> 63
      | _ -> -1 in
    if k >= 0 then begin
      v := ((!v land 0xffff) lsl 6) lor k;
      n := !n + 6;
      if !n >= 8 then begin
        n := !n - 8;
        Buffer.add_char out (Char.chr ((!v lsr !n) land 255))
      end
    end
  done;
  Buffer.contents out

let buffers j (a : acc) dir =
  List.iter (fun e ->
    let e = json_text j e in
    let has sub =
      let rec go i =
        i + String.length sub <= String.length e
        && (String.sub e i (String.length sub) = sub || go (i + 1)) in
      go 0 in
    if has "_compression" || has "_instancing" then
      a.why <- a.why ^ ": it needs the glTF extension " ^ e
               ^ ", which Bob does not read")
    (json_list j 0 (key_index "extensionsRequired"));
  List.map (fun b ->
    let uri = json_name j b (key_index "uri") in
    let data =
      if String.length uri >= 5 && String.sub uri 0 5 = "data:"
      then base64 uri
      else if uri = "" then ""
      else begin
        (* upstream: a buffer file must sit beside the glTF *)
        let plain_name =
          not (String.contains uri '/')
          && not (String.contains uri '\\')
          && not (String.length uri >= 2 && uri.[1] = ':')
          && uri <> ".." && uri <> "." in
        if not plain_name then begin
          a.bad <- true;
          if a.why = "" then
            a.why <- "buffer " ^ uri
                     ^ " is not beside it: only a file beside "
                     ^ "the glTF is read";
          ""
        end else
          match (try
                   let ic = open_in_bin
                     (if dir = "" then uri else dir ^ "/" ^ uri) in
                   let d = really_input_string ic
                     (in_channel_length ic) in
                   close_in ic; Some d
                 with _ -> None) with
          | Some d -> d
          | None ->
            a.bad <- true;
            if a.why = "" then
              a.why <- "reading " ^ uri
                       ^ ": No such file or directory (os error 2)";
            ""
      end in
    ((if data = "" then uri else ""), data))
    (json_list j 0 (key_index "buffers"))

(* 3x4 matrix, row-major, point transform *)
type mat = float array

let mat_ident () =
  [|1.;0.;0.;0.; 0.;1.;0.;0.; 0.;0.;1.;0.|]

let mat_mul a b =
  let m = Array.make 12 0. in
  for r = 0 to 2 do
    for c = 0 to 2 do
      m.(r * 4 + c) <-
        a.(r * 4) *. b.(c) +. a.(r * 4 + 1) *. b.(4 + c)
        +. a.(r * 4 + 2) *. b.(8 + c)
    done;
    m.(r * 4 + 3) <-
      a.(r * 4) *. b.(3) +. a.(r * 4 + 1) *. b.(7)
      +. a.(r * 4 + 2) *. b.(11) +. a.(r * 4 + 3)
  done;
  m

let mat_point m p =
  v3 (m.(0) *. p.x +. m.(1) *. p.y +. m.(2) *. p.z +. m.(3))
     (m.(4) *. p.x +. m.(5) *. p.y +. m.(6) *. p.z +. m.(7))
     (m.(8) *. p.x +. m.(9) *. p.y +. m.(10) *. p.z +. m.(11))

let mat_det m =
  m.(0) *. (m.(5) *. m.(10) -. m.(6) *. m.(9))
  -. m.(1) *. (m.(4) *. m.(10) -. m.(6) *. m.(8))
  +. m.(2) *. (m.(4) *. m.(9) -. m.(5) *. m.(8))

let quat_turn (qx, qy, qz, qw) p =
  let u = v3 qx qy qz in
  add p (add (mul (cross u p) (2. *. qw))
             (mul (cross u (cross u p)) 2.))

let gltf j files bin (a : acc) =
  let lists = Array.init 6 (fun k -> json_list j 0 k) in
  let item k i = match List.nth_opt lists.(k) i with
    | Some v -> v | None -> no in
  a.bad <- j.bad;
  let values acc n =
    let acc_o = item 0 acc in
    let view = item 1 (json_int j acc_o (key_index "bufferView")) in
    let k = json_int j view (key_index "buffer") in
    let data = match List.nth_opt files k with
      | Some (_, d) -> d | None -> "" in
    let data = if k = 0 && data = "" then bin else data in
    let whole o key =
      min (1 lsl 40)
        (int_of_float (max 0. (json_real j o (key_index key) 0.))) in
    let t = json_int j acc_o (key_index "componentType") - 5120 in
    let size = if t >= 0 && t < 8 then sizes.(t) else 1 in
    let count = whole acc_o "count" in
    let step0 = whole view "byteStride" in
    (* upstream 1.3.3: a colour may have an alpha, stepped over *)
    let width =
      if json_text j (json_get j acc_o (key_index "type")) = "VEC4"
      then 4 else n in
    let step = if step0 = 0 then size * width else step0 in
    let start = whole view "byteOffset" + whole acc_o "byteOffset" in
    let normalized =
      json_text j (json_get j acc_o (key_index "normalized")) = "true" in
    let top =
      if t < 4 && normalized then
        float_of_int ((if size = 1 then 255 else 65535)
                      lsr (1 - (t land 1)))
      else 1. in
    if t > 6 || t < 0 || count > String.length data
       || start + step * max 0 (count - 1) + size * width
          > String.length data
    then []
    else
      List.init count (fun i ->
        let at = start + i * step in
        let x k = if k < n
          then
            (* upstream 1.3.2: signed lowest stands for -1 *)
            max (if top > 1. then -1. else -1e300)
              (number data (at + size * k) t false /. top)
          else 0. in
        v3 (x 0) (x 1) (x 2)) in
  let material k p =
    if k = no then p
    else
      let pbr = json_get j k (key_index "pbrMetallicRoughness") in
      let color, alpha =
        json_nums j pbr (key_index "baseColorFactor") 1. in
      { p with
        color; alpha;
        mat_name = json_name j k (key_index "name");
        emissive = fst (json_nums j k (key_index "emissiveFactor") 0.);
        metallic = json_real j pbr (key_index "metallicFactor") 1.;
        roughness = json_real j pbr (key_index "roughnessFactor") 1. } in
  let primitive prim at =
    let pos = values
      (json_int j (json_get j prim (key_index "attributes"))
         (key_index "POSITION")) 3 in
    let verts = Array.of_list (List.map (fun p ->
      let q = mat_point at p in v3 q.x (-.q.z) q.y) pos) in
    let ki = json_int j prim (key_index "indices") in
    let ids =
      if ki = no then List.init (Array.length verts) (fun i -> i)
      else List.map (fun x -> index_of x.x) (values ki 1) in
    let ids = Array.of_list ids in
    let mode = json_int j prim (key_index "mode") in
    let flip = mat_det at < 0. in
    (* TEXCOORD_0 kept like OBJ vt (was dropped): per-vertex
       uv, glTF v down -> internal v up, corners follow the
       same flip as faces *)
    let tex = values
      (json_int j (json_get j prim (key_index "attributes"))
         (key_index "TEXCOORD_0")) 2 in
    let tex = Array.of_list tex in
    (* upstream 1.3.3: vertex colours COLOR_0 *)
    let colors = Array.of_list (values
      (json_int j (json_get j prim (key_index "attributes"))
         (key_index "COLOR_0")) 3) in
    let have_tex = Array.length tex = Array.length verts
                   && Array.length tex > 0 in
    let faces = ref [] and uvs = ref [] in
    let i = ref 2 in
    while !i < Array.length ids && mode > 3 do
      let a0 = ids.(if mode = 6 then 0 else !i - 2) in
      let b0 = ids.(!i - 1) and c0 = ids.(!i) in
      let (f, g) =
        if flip <> (mode = 5 && !i land 1 = 1)
        then ([ a0; c0; b0 ], [ a0; c0; b0 ])
        else ([ a0; b0; c0 ], [ a0; b0; c0 ]) in
      faces := f :: !faces;
      if have_tex then
        uvs := List.map (fun k ->
          if k >= 0 && k < Array.length tex
          then (tex.(k).x, 1. -. tex.(k).y) else (0., 0.)) g
          :: !uvs;
      i := !i + if mode = 5 || mode = 6 then 1 else 3
    done;
    ({ Mesh.verts; faces = List.rev !faces },
     Array.length verts > 0 && Array.length ids > 0,
     (if have_tex then List.rev !uvs else []),
     (if Array.length colors = Array.length verts
      then colors else [||])) in
  let place o =
    let t, _ = json_nums j o (key_index "translation") 0. in
    let qv, qw = json_nums j o (key_index "rotation") 0. in
    let s, _ = json_nums j o (key_index "scale") 1. in
    let l = json_list j o (key_index "matrix") in
    let m = mat_ident () in
    m.(3) <- t.x; m.(7) <- t.y; m.(11) <- t.z;
    for i = 0 to 11 do
      let c = i land 3 and r = i / 4 in
      if List.length l = 16 then
        m.(i) <- json_num j (List.nth l (c * 4 + r)) 0.
      else if c < 3 then begin
        let axis = [| v3 1. 0. 0.; v3 0. 1. 0.; v3 0. 0. 1. |].(c) in
        let turned = quat_turn (qv.x, qv.y, qv.z, qw) axis in
        let sc = [| s.x; s.y; s.z |].(c) in
        m.(i) <- [| turned.x; turned.y; turned.z |].(r) *. sc
      end
    done;
    m in
  (* upstream 1.3.3 read::shading: area-weighted mean of the
     clamped triangle-average vertex colours; triangles split
     into 2..64 colours (255 steps in sqrt light) become
     shades, more or one colour leaves none. Shade meshes
     are triangle soup in part coordinates, uv corners kept. *)
  let shading name colors (m : Mesh.mesh) uv base =
    let clamp01 x =
      if not (Float.is_finite x) then 0.
      else max 0. (min 1. x) in
    let level x =
      let v = sqrt (max 0. x) *. 255. +. 0.5 in
      if not (Float.is_finite v) || v <= 0. then 0
      else if v >= 255. then 255 else int_of_float v in
    let sum = ref zero and area = ref 0. in
    let groups = ref [] in
    List.iteri (fun fi f ->
      match f with
      | [i0; i1; i2] ->
        let at arr i =
          if i >= 0 && i < Array.length arr then arr.(i) else zero in
        let v0 = at colors i0 and v1 = at colors i1
        and v2 = at colors i2 in
        let v = v3 (clamp01 ((v0.x +. v1.x +. v2.x) /. 3.))
                   (clamp01 ((v0.y +. v1.y +. v2.y) /. 3.))
                   (clamp01 ((v0.z +. v1.z +. v2.z) /. 3.)) in
        let p0 = at m.Mesh.verts i0 and p1 = at m.Mesh.verts i1
        and p2 = at m.Mesh.verts i2 in
        let size = max (len (cross (sub p1 p0) (sub p2 p0))) 1e-300 in
        sum := add !sum (mul v size);
        area := !area +. size;
        let key = (level v.x, level v.y, level v.z) in
        let fuv = match List.nth_opt uv fi with
          | Some u -> u | None -> [] in
        (match List.find_opt (fun (k, _, _, _) -> k = key) !groups with
         | Some _ ->
           groups := List.map (fun (k, c, tris, uvs) ->
             if k = key
             then (k, c, (p0, p1, p2) :: tris,
                   if fuv = [] then uvs else fuv :: uvs)
             else (k, c, tris, uvs)) !groups
         | None ->
           groups := !groups @ [(key, v, [(p0, p1, p2)],
                                 if fuv = [] then [] else [fuv])])
      | _ -> ()) m.Mesh.faces;
    let mean = if !area > 0. then mul !sum (1. /. !area) else zero in
    let shades =
      if List.length !groups < 2 || List.length !groups > 64
      then []
      else List.mapi (fun gi (_, v, tris, uvs) ->
        let tris = List.rev tris in
        let verts = Array.of_list
          (List.concat_map (fun (a, b, c) -> [a; b; c]) tris) in
        let faces = List.mapi (fun ti _ ->
          [ti * 3; ti * 3 + 1; ti * 3 + 2]) tris in
        { (plain_part (Printf.sprintf "%s_color%d" name (gi + 1))
             { Mesh.verts; faces }) with
          uv = List.rev uvs;
          color = v3 (base.x *. v.x) (base.y *. v.y) (base.z *. v.z) })
        !groups in
    (mean, shades) in
  let mesh_parts k name at =
    let name = if name = "" then json_name j k (key_index "name")
               else name in
    List.iter (fun prim ->
      if not a.bad then begin
        let m, ok, uv, colors = primitive prim at in
        a.bad <- a.bad || not ok;
        if not a.bad then begin
          let mk = item 4 (json_int j prim (key_index "material")) in
          let p = material mk { (plain_part name m) with uv } in
          let p =
            if Array.length colors = 0 || m.Mesh.faces = [] then p
            else begin
              (* colours are times the material colour, white
                 without one (upstream) *)
              let base = if mk = no then v3 1. 1. 1. else p.color in
              let (mean, shades) = shading name colors m uv base in
              { p with
                color = v3 (base.x *. mean.x) (base.y *. mean.y)
                           (base.z *. mean.z);
                shades = List.map (fun sh ->
                  { sh with alpha = p.alpha;
                            metallic = p.metallic;
                            roughness = p.roughness;
                            emissive = p.emissive }) shades }
            end in
          add_part a p
        end
      end) (json_list j k (key_index "primitives")) in
  let scene = item 5 (int_of_float (json_real j 0 (key_index "scene") 0.)) in
  let todo = Queue.create () in
  Queue.add (scene, mat_ident (), true) todo;
  let done_count = ref 0 in
  while not (Queue.is_empty todo) && go a 16384 do
    let o, at, is_scene = Queue.pop todo in
    let at =
      if is_scene then at
      else begin
        a.bad <- a.bad || o = no
                 || !done_count > List.length lists.(2);
        mat_mul at (place o)
      end in
    let kids = json_list j o
      (key_index (if is_scene then "nodes" else "children")) in
    List.iter (fun n ->
      Queue.add (item 2 (int_of_float (json_num j n (-1.))),
                 at, false) todo) kids;
    if not is_scene then
      mesh_parts (item 3 (json_int j o (key_index "mesh")))
        (json_name j o (key_index "name")) at;
    incr done_count
  done

(* ---- zip / XML / 3MF ---- *)

let unzip_models b (a : acc) =
  let i = ref (max 0 (String.length b - 22)) in
  while word b !i <> 0x06054b50 && !i > 0 do decr i done;
  let two i = word b i land 0xffff in
  let at = ref (word b (!i + 16)) in
  let out = Buffer.create 4096 in
  for _ = 1 to two (!i + 10) do
    let packed = word b (!at + 20) in
    let size = word b (!at + 24) in
    let long = two (!at + 28) in
    let from = word b (!at + 42) in
    let name = text_of b (!at + 46) long in
    let stored = two (!at + 10) = 0 in
    a.bad <- a.bad || word b !at <> 0x02014b50;
    let rels = name = "_rels/.rels" in
    if rels || (String.length name >= 6
       && String.sub name (String.length name - 6) 6 = ".model") then begin
      let start = from + 30 + two (from + 26) + two (from + 28) in
      if start > String.length b || packed > String.length b - start
      then a.bad <- true;
      let z = text_of b start packed in
      ignore (go a (if size / 1032 > packed then no else size));
      if not a.bad then begin
        let d = if stored then z else inflate z size in
        a.bad <- a.bad || String.length d <> size;
        (* upstream 1.3.2: rels in front, says root model *)
        if rels then begin
          let rest = Buffer.contents out in
          Buffer.clear out;
          Printf.bprintf out "<file path=\"/%s\">%s%s" name d rest
        end else
          Printf.bprintf out "<file path=\"/%s\">%s" name d
      end
    end;
    at := !at + 46 + long + two (!at + 30) + two (!at + 32)
  done;
  Buffer.contents out

type tags = { s : string; mutable i : int }

let find_from s sub from =
  let n = String.length s and m = String.length sub in
  let rec go i =
    if i + m > n then None
    else if String.sub s i m = sub then Some i
    else go (i + 1) in
  go (max 0 from)

let next_tag t =
  let rec go () =
    match find_from t.s "<" t.i with
    | None -> None
    | Some lt ->
      let from = lt + 1 in
      let note = raw t.s from 3 true = 0x212d2d in
      (match find_from t.s (if note then "-->" else ">") from with
       | None -> None
       | Some stop ->
         t.i <- stop + 1;
         if note then go ()
         else
           let tag = String.sub t.s from (stop - from) in
           let k = ref 0 in
           while !k < String.length tag && Char.code tag.[!k] > 32 do
             incr k
           done;
           let k = if !k = String.length tag && !k > 1
                      && tag.[!k - 1] = '/' then !k - 1 else !k in
           let name = String.sub tag 0 k in
           let rest = String.sub tag k (String.length tag - k) in
           let name = match String.index_opt name ':' with
             | Some p -> String.sub name (p + 1)
                           (String.length name - p - 1)
             | None -> name in
           Some (name, rest)) in
  go ()

let attr t key =
  let rec go i =
    match find_from t key i with
    | None -> ""
    | Some k ->
      let gap q =
        let q = ref q in
        while (let c = byte t !q in c >= 1 && c <= 32) do
          incr q
        done;
        !q in
      let q = gap (k + String.length key) in
      if k > 0 && (Char.code t.[k - 1] <= 32 || t.[k - 1] = ':')
         && byte t q = Char.code '=' then
        let q = gap (q + 1) in
        let quote = if byte t q = Char.code '\'' then "'" else "\"" in
        let from = q + 1 in
        (match find_from t quote from with
         | Some stop -> String.sub t from (stop - from)
         | None -> "")
      else go q in
  go 0

let plain s =
  let buf = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    if s.[!i] = '&' then begin
      let entities = [ ("&amp;", '&'); ("&lt;", '<'); ("&gt;", '>');
                       ("&quot;", '"'); ("&apos;", '\'') ] in
      let matched = List.find_opt (fun (e, _) ->
        !i + String.length e <= String.length s
        && String.sub s !i (String.length e) = e) entities in
      match matched with
      | Some (e, c) -> Buffer.add_char buf c; i := !i + String.length e
      | None -> Buffer.add_char buf '&'; incr i
    end else begin
      Buffer.add_char buf s.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let matrix_of s =
  let words = String.split_on_char ' ' s
    |> List.filter (fun w -> w <> "") in
  let m = mat_ident () in
  List.iteri (fun n w ->
    if n < 12 then
      m.((n mod 3) * 4 + n / 3) <-
        (match float_of_string_opt w with Some x -> x | None -> nan))
    words;
  m

let transform_mesh (m : Mesh.mesh) at =
  { Mesh.verts = Array.map (mat_point at) m.Mesh.verts;
    faces = m.Mesh.faces }

let mf3 b (a : acc) =
  let text = unzip_models b a in
  let file = ref "" and list_id = ref "" in
  let root = ref "" and cur_unit = ref "" in
  let after_slash s =
    match String.rindex_opt s '/' with
    | Some i -> String.sub s (i + 1) (String.length s - i - 1)
    | None -> s in
  let ends_with s suf =
    String.length s >= String.length suf
    && String.sub s (String.length s - String.length suf)
         (String.length suf) = suf in
  let objects = ref [] in   (* file, id, name, verts, faces *)
  let bases = ref [] in     (* list id, index, name, colour *)
  let base_count = ref 0 in
  let obj_mat = ref [] in   (* object index, pid, pindex *)
  let links = ref [] in     (* owner index or no, file, id, matrix *)
  let t = { s = text; i = 0 } in
  let rec loop () =
    if not a.bad then
      match next_tag t with
      | None -> ()
      | Some (tag, attrs) ->
        let path = attr attrs "path" in
        let path = if String.length path > 0 && path.[0] = '/'
          then String.sub path 1 (String.length path - 1) else path in
        (match tag with
         | "Relationship" ->
           if ends_with (attr attrs "Type") "/3dmodel" then
             root := attr attrs "Target"
         | "item" | "component" ->
           let owner =
             if tag = "item" then begin
               (* upstream 1.3.2: only root plate counts *)
               let of_ =
                 if !root = ""
                    || after_slash !root = after_slash !file
                 then no else no - 1 in
               if of_ = no || a.unit = "" then a.unit <- !cur_unit;
               of_
             end else List.length !objects - 1 in
           links := (owner,
                     (if path = "" then !file else path),
                     attr attrs "objectid",
                     matrix_of (attr attrs "transform")) :: !links
         | "object" ->
           obj_mat := !obj_mat
             @ [ (List.length !objects, attr attrs "pid",
                  attr attrs "pindex") ];
           objects := !objects
             @ [ (!file, attr attrs "id", attr attrs "name",
                  ref [], ref []) ]
         | "basematerials" ->
           list_id := attr attrs "id"; base_count := 0
         | "base" ->
           let hex = attr attrs "displaycolor" in
           let chan i =
             if String.length hex >= i + 2
             then (match int_of_string_opt
                     ("0x" ^ String.sub hex i 2) with
                   | Some n -> float_of_int n /. 255.
                   | None -> 0.8)
             else 0.8 in
           (* displaycolor is sRGB; stored colour is linear *)
           let lin x = if x <= 0.04045 then x /. 12.92
                       else ((x +. 0.055) /. 1.055) ** 2.4 in
           bases := !bases
             @ [ (!list_id, !base_count, plain (attr attrs "name"),
                  v3 (lin (chan 1)) (lin (chan 3)) (lin (chan 5))) ];
           incr base_count
         | "file" -> file := path
         | "model" -> cur_unit := attr attrs "unit"
         | "vertex" ->
           (match List.rev !objects with
            | (_, _, _, verts, _) :: _ ->
              let num k = match float_of_string_opt (attr attrs k) with
                | Some x -> x | None -> nan in
              verts := v3 (num "x") (num "y") (num "z") :: !verts
            | [] -> ())
         | "triangle" ->
           (match List.rev !objects with
            | (_, _, _, _, faces) :: _ ->
              let idx k = index_of
                (match float_of_string_opt (attr attrs k) with
                 | Some x -> x | None -> nan) in
              faces := [ idx "v1"; idx "v2"; idx "v3" ] :: !faces
            | [] -> ())
         | _ -> ());
        loop () in
  loop ();
  let objects = Array.of_list !objects in
  let todo = ref [] in
  let open_links owner at deep =
    List.iter (fun (o, f, id, m) ->
      if o = owner then todo := (deep, f, id, mat_mul at m) :: !todo)
      !links in
  open_links no (mat_ident ()) 0;
  if !todo = [] then open_links (no - 1) (mat_ident ()) 0;
  while !todo <> [] && not a.bad do
    let deep, f, id, at = List.hd !todo in
    todo := List.tl !todo;
    let k = ref no in
    Array.iteri (fun i (of_, oid, _, _, _) ->
      if oid = id && of_ = f && !k = no then k := i) objects;
    a.bad <- a.bad || !k = no || deep > 64;
    if not a.bad then begin
      let before = List.length !todo in
      open_links !k at (deep + 1);
      ignore before;
      ignore (go a 16384);
      let _, _, name, verts, faces = objects.(!k) in
      let m = { Mesh.verts = Array.of_list (List.rev !verts);
                faces = List.rev !faces } in
      let p = plain_part (plain name) (transform_mesh m at) in
      let p = match List.find_opt (fun (i, _, _) -> i = !k)
                      !obj_mat with
        | Some (_, pid, pindex) when pid <> "" ->
          (match List.find_opt (fun (lid, idx, _, _) ->
                   lid = pid
                   && idx = (match int_of_string_opt pindex with
                             | Some n -> n | None -> 0)) !bases with
           | Some (_, _, bname, bcolor) ->
             { p with mat_name = bname; color = bcolor }
           | None -> p)
        | _ -> p in
      add_part a p
    end
  done

(* ---- numbers stream: PLY / OFF / STL ---- *)

type numbers = { b : string; mutable i : int; kind : int;
                 mutable bad : bool }

let num_line r =
  while r.i < String.length r.b && r.b.[r.i] <> '\n' do r.i <- r.i + 1 done

let num_word r =
  while r.i < String.length r.b && Char.code r.b.[r.i] <= 35 do
    if r.b.[r.i] = '#' then num_line r;
    r.i <- r.i + 1
  done;
  let from = r.i in
  while r.i < String.length r.b && Char.code r.b.[r.i] > 32 do
    r.i <- r.i + 1
  done;
  text_of r.b from (r.i - from)

let num_next r t =
  let x =
    if r.kind = 0 then
      (match float_of_string_opt (num_word r) with
       | Some x -> x | None -> nan)
    else begin
      let i = r.i in
      r.i <- i + sizes.(t land 7);
      r.bad <- r.bad || r.i > String.length r.b;
      number r.b i t (r.kind = 2)
    end in
  r.bad <- r.bad || not (Float.is_finite x);
  x

let num_list r l t =
  let n = int_of_float (num_next r l) in
  let out = ref [] in
  while List.length !out < n && not r.bad do
    out := index_of (num_next r t) :: !out
  done;
  List.rev !out

let stl_binary b =
  let n = word b 80 in
  if n > max 0 (String.length b - 84) / 50 then None
  else
    let r = { b; i = 84; kind = 1; bad = false } in
    let verts = ref [] and faces = ref [] and nv = ref 0 in
    for _ = 1 to n do
      r.i <- r.i + 12;
      let f = List.init 3 (fun _ ->
        let x = num_next r 6 in
        let y = num_next r 6 in
        let z = num_next r 6 in
        verts := v3 x y z :: !verts;
        incr nv;
        !nv - 1) in
      faces := f :: !faces;
      r.i <- r.i + 2
    done;
    if r.bad then None
    else Some { Mesh.verts = Array.of_list (List.rev !verts);
                faces = List.rev !faces }

let stl_ascii b =
  let verts = ref [] and faces = ref [] and nv = ref 0 in
  let cur = ref [] in
  List.iter (fun line ->
    let words = String.split_on_char ' ' (String.trim line)
      |> List.filter (fun w -> w <> "") in
    let words =
      let rec cut = function
        | [] -> []
        | w :: _ when String.length w > 0 && w.[0] = '#' -> []
        | w :: rest -> w :: cut rest in
      cut words in
    match words with
    | "vertex" :: x :: y :: z :: _ ->
      (match float_of_string_opt x, float_of_string_opt y,
             float_of_string_opt z with
       | Some x, Some y, Some z ->
         verts := v3 x y z :: !verts;
         cur := !nv :: !cur;
         incr nv;
         if List.length !cur = 3 then begin
           faces := List.rev !cur :: !faces;
           cur := []
         end
       | _ -> ())
    | _ -> ()) (String.split_on_char '\n' b);
  { Mesh.verts = Array.of_list (List.rev !verts);
    faces = List.rev !faces }

let ply_types =
  [| "char"; "uchar"; "short"; "ushort"; "int"; "uint"; "float";
     "double"; "int8"; "uint8"; "int16"; "uint16"; "int32";
     "uint32"; "float32"; "float64"; "list" |]

let which w table =
  let rec go i = if i >= Array.length table then Array.length table
    else if table.(i) = w then i else go (i + 1) in
  go 0

let ply_off b (a : acc) =
  let r = { b; i = 0; kind = 0; bad = false } in
  let first = num_word r in
  let is_off =
    String.length first >= 3
    && String.sub first (String.length first - 3) 3 = "OFF" in
  let elements = ref [] in  (* kind, count *)
  let props = ref [] in     (* type, list type or no, element*16+name *)
  if is_off then begin
    for k = 0 to 2 do props := !props @ [ (7, no, k) ] done;
    props := !props @ [ (5, 5, 22) ];
    for k = 0 to 1 do
      elements := !elements @ [ (k, int_of_float (num_next r 0)) ]
    done;
    ignore (num_next r 0)
  end;
  let kind = ref 0 in
  if not is_off then begin
    let rec header () =
      if not r.bad then
        match which (num_word r)
          [| "comment"; "obj_info"; "format"; "element";
             "property"; "end_header" |] with
        | 0 | 1 -> num_line r; header ()
        | 2 ->
          kind := which (num_word r)
            [| "ascii"; "binary_little_endian";
               "binary_big_endian" |];
          header ()
        | 3 ->
          let ek = which (num_word r) [| "vertex"; "face" |] in
          let count = match int_of_string_opt (num_word r) with
            | Some n -> n | None -> no in
          elements := !elements @ [ (ek, count) ];
          header ()
        | 4 ->
          let t = ref (which (num_word r) ply_types) in
          let l = ref no in
          if !t = 16 then begin
            l := min 16 (which (num_word r) ply_types);
            t := which (num_word r) ply_types
          end;
          r.bad <- !t > 15 || !l = 16 || List.length !props > 999;
          let name = min 8 (which (num_word r)
            [| "x"; "y"; "z"; "red"; "green"; "blue";
               "vertex_indices"; "vertex_index" |]) in
          if !elements <> [] then
            props := !props
              @ [ (!t mod 8, (if !l = no then no else !l mod 8),
                   (List.length !elements - 1) * 16 + name) ];
          header ()
        | 5 -> ()
        | _ -> r.bad <- r.i >= String.length b; header () in
    header ();
    r.bad <- r.bad || !kind > 2;
    num_line r;
    r.i <- r.i + 1
  end;
  let r = { r with kind = !kind } in
  let verts = ref [] and faces = ref [] in
  let look = ref zero in
  let same = ref (List.exists (fun (_, _, n) -> n land 15 = 3) !props) in
  List.iteri (fun e (ekind, count) ->
    if count < 0 || count > String.length b then r.bad <- true;
    let k = ref 0 in
    while !k < count && not r.bad do
      let kk = !k in
      incr k;
      begin
        let v = Array.make 16 0. in
        List.iter (fun (t, l, name) ->
          if name / 16 = e then
            let name = name land 15 in
            if l = no then begin
              let x = num_next r t in
              v.(name) <- if t land 7 = 1 then x /. 255. else x
            end else begin
              let f = num_list r l t in
              if ekind = 1 && List.length f > 2 && name > 5 && name < 8
              then faces := f :: !faces
            end) !props;
        if ekind = 0 then begin
          verts := v3 v.(0) v.(1) v.(2) :: !verts;
          let c = v3 v.(3) v.(4) v.(5) in
          same := !same && (kk = 0 || c = !look);
          look := c
        end;
        if is_off then num_line r
      end
    done) !elements;
  a.bad <- a.bad || r.bad;
  let m = { Mesh.verts = Array.of_list (List.rev !verts);
            faces = List.rev !faces } in
  let p = plain_part "part" m in
  if !same then
    let lin x = if x <= 0.04045 then x /. 12.92
      else ((x +. 0.055) /. 1.055) ** 2.4 in
    { p with color = v3 (lin !look.x) (lin !look.y) (lin !look.z) }
  else p

(* ---- OBJ ---- *)

let obj b (a : acc) =
  let verts = ref [] in
  let uvs = ref [] in
  let groups = ref [] in  (* name, faces, face uvs *)
  let cur_name = ref "part" and cur_faces = ref [] in
  (* running counts: List.length per face is O(n^2) on a
     220k-vert / 441k-face OBJ (load >100s) *)
  let nv_count = ref 0 and nt_count = ref 0 in
  let cur_uvs = ref [] in
  let flush () =
    if !cur_faces <> [] then
      groups := (!cur_name, List.rev !cur_faces,
                 List.rev !cur_uvs) :: !groups;
    cur_faces := []; cur_uvs := [] in
  List.iter (fun line ->
    let words = String.split_on_char ' ' (String.trim line)
      |> List.filter (fun w -> w <> "") in
    let words =
      let rec cut = function
        | [] -> []
        | w :: _ when String.length w > 0 && w.[0] = '#' -> []
        | w :: rest -> w :: cut rest in
      cut words in
    match words with
    | "v" :: x :: y :: z :: _ ->
      (match float_of_string_opt x, float_of_string_opt y,
             float_of_string_opt z with
       | Some x, Some y, Some z
         when Float.is_finite x && Float.is_finite y
              && Float.is_finite z ->
           verts := v3 x y z :: !verts; incr nv_count
       | _ ->
           (* upstream inspect: an inf/nan vertex is an error,
              not a part (bench 31_inspect_bad_obj) *)
           a.bad <- true;
           if a.why = "" then
             a.why <- "a vertex is not a finite number")
    | "vt" :: rest ->
      (* upstream: every vt line keeps its slot, empty or
         broken ones as an invalid (nan) entry, so later
         1-based indices do not shift; one component is (u,0) *)
      let num = function
        | x :: _ -> (match float_of_string_opt x with
                     | Some v -> v | None -> Float.nan)
        | [] -> Float.nan in
      let x = num rest in
      let y = match rest with
        | _ :: y :: _ -> num [y] | _ -> 0. in
      uvs := (x, y) :: !uvs; incr nt_count
    | "o" :: name :: _ | "g" :: name :: _ ->
      flush (); cur_name := name
    | "f" :: rest ->
      let nv = !nv_count in
      let nt = !nt_count in
      let corners = List.filter_map (fun w ->
        match String.split_on_char '/' w with
        | head :: rest ->
            (match int_of_string_opt head with
             | Some i when i > 0 || i < 0 ->
                 let vi = if i > 0 then i - 1 else nv + i in
                 let ti = match rest with
                   | t :: _ ->
                       (match int_of_string_opt t with
                        | Some j when j > 0 -> j - 1
                        | Some j when j < 0 -> nt + j
                        | _ -> -1)
                   | [] -> -1 in
                 Some (vi, ti)
             | _ -> None)
        | [] -> None) rest in
      if List.length corners >= 3 then begin
        cur_faces := List.map fst corners :: !cur_faces;
        cur_uvs := List.map snd corners :: !cur_uvs
      end
    | _ -> ()) (String.split_on_char '\n' b);
  flush ();
  let verts = Array.of_list (List.rev !verts) in
  let uvs = Array.of_list (List.rev !uvs) in
  List.iter (fun (name, faces, face_uvs) ->
    (* upstream inspect: a face naming a missing vertex is an
       error (bench 31_inspect_bad_obj), checked against the
       whole file's vertices so forward references still load *)
    if List.exists (List.exists
          (fun vi -> vi < 0 || vi >= Array.length verts)) faces
    then begin
      a.bad <- true;
      if a.why = "" then
        a.why <- "a face names a vertex that is not there"
    end;
    (* per face: a face whose vt are all there and finite
       keeps them; a face without (none, out of range, nan)
       is boxed on later, marked [] here *)
    let mapped = List.map (fun tis ->
      if tis <> []
         && List.for_all (fun ti ->
              ti >= 0 && ti < Array.length uvs
              && (let (u, v) = uvs.(ti) in
                  Float.is_finite u && Float.is_finite v)) tis
      then List.map (fun ti -> uvs.(ti)) tis else []) face_uvs in
    let uv = if List.exists (fun f -> f <> []) mapped
             then mapped else [] in
    add_part a { (plain_part name { Mesh.verts; faces }) with uv })
    (List.rev !groups)

(* ---- dispatch ---- *)

let load_bytes ?(path = "") data =
  let a = make_acc () in
  let lower = String.lowercase_ascii path in
  let ends suf =
    String.length lower >= String.length suf
    && String.sub lower (String.length lower - String.length suf)
         (String.length suf) = suf in
  let starts pre =
    String.length data >= String.length pre
    && String.sub data 0 (String.length pre) = pre in
  if ends ".3mf" || starts "PK\003\004" then mf3 data a
  else if ends ".glb" || ends ".gltf" || starts "glTF" then begin
    let text, bin = gltf_text data in
    let j = json_new text in
    let files = buffers j a (Filename.dirname path) in
    gltf j files bin a
  end else if ends ".ply" || ends ".off" || starts "ply"
              || starts "OFF" || starts "STOFF" then
    (* gaussian splat PLY has no faces: never fake triangles.
       It loads through Gaussian / load_gaussian / inspect. *)
    (match Gaussian.classify data with
     | `Gaussian ->
         a.bad <- true;
         a.why <- (match Gaussian.of_ply_bytes data with
           | Ok g -> Printf.sprintf
               "gaussian splat PLY (%s): not a mesh; use \
                load_gaussian() or bob inspect"
               (Gaussian.report g)
           | Error msg -> msg)
     | _ -> add_part a (ply_off data a))
  else if ends ".obj" then obj data a
  else if ends ".stl" || starts "solid" then begin
    let len = String.length data in
    let exact_binary =
      len >= 84 && len = 84 + word data 80 * 50 in
    if exact_binary then
      (match stl_binary data with
       | Some m -> add_part a (plain_part "part" m)
       | None ->
         a.bad <- true; a.why <- "the STL file is cut short")
    else if starts "solid"
            && (let rec has i =
                  i + 8 <= len
                  && (String.sub data i 8 = "endsolid"
                      || has (i + 1)) in
                has 0) then begin
      let m = stl_ascii data in
      if m.Mesh.faces = [] then begin
        a.bad <- true; a.why <- "the STL file is cut short"
      end else add_part a (plain_part "part" m)
    end else begin
      a.bad <- true; a.why <- "the STL file is cut short"
    end
  end
  else begin
    (* sniff: binary STL size equation, else OBJ *)
    match stl_binary data with
    | Some m when m.Mesh.faces <> []
                  && String.length data = 84 + word data 80 * 50 ->
      add_part a (plain_part "part" m)
    | _ -> obj data a
  end;
  (* upstream cli.rt load_file: a file of one mesh (stl, obj,
     ply, off) has it by the name of the file -- OBJ o/g
     groups are not parts, the whole file is one part named
     by its stem *)
  let single =
    List.exists ends [".stl"; ".obj"; ".ply"; ".off"]
    || not (ends ".3mf" || ends ".glb" || ends ".gltf"
            || starts "PK\003\004" || starts "glTF") in
  let parts = List.rev a.parts in
  let parts =
    if not single || parts = [] then parts
    else begin
      let stem =
        let b = Filename.basename path in
        match String.rindex_opt b '.' with
        | Some i when i > 0 -> String.sub b 0 i
        | _ -> if b = "" then "part" else b in
      let mesh = List.fold_left (fun acc (p : part) ->
        Mesh.append acc p.mesh) Mesh.empty parts in
      let uv =
        if List.exists (fun (p : part) -> p.uv <> []) parts
        then List.concat_map (fun (p : part) ->
          if p.uv <> [] then p.uv
          else List.map (fun _ -> []) p.mesh.Mesh.faces) parts
        else [] in
      [ { (List.hd parts) with name = stem; mesh; uv;
          shades = [] } ]
    end in
  { path; parts; unit = a.unit; bad = a.bad; why = a.why }

let load_file path =
  let ic = open_in_bin path in
  let data = really_input_string ic (in_channel_length ic) in
  close_in ic;
  load_bytes ~path data
