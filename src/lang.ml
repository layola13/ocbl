(* lang.ml -- counterpart of upstream bob src/lang.rt (6100 lines).
   Core copied here: lexer, parser, values, scene defaults,
   argument/alias/unit handling, binop, math functions, primitive
   construction and the evaluator skeleton with a handler hook
   for the remaining surfaces (ops/render/rig/export wiring in
   blender_common). Unknown calls fail loudly, never stubbed. *)

open Math

type fail = string
exception Fail of fail
let fail msg = raise (Fail msg)

type pos = { line : int; col : int }
let pos line col = { line; col }
let pos_str p = Printf.sprintf "line %d col %d" p.line p.col

(* ---------------------------------------------------------------- lexer *)

type tok = Num of float | Str of string | Id of string
         | Sym of string | Nl | Eof
type token = { t : tok; line : int; col : int }

let tok_text = function
  | Num v -> if v = floor v && abs_float v < 1e15
             then string_of_int (int_of_float v) else string_of_float v
  | Str x -> "\"" ^ x ^ "\""
  | Id x | Sym x -> "'" ^ x ^ "'"
  | Nl -> "end of line"
  | Eof -> "end of script"

let is_id_start c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_digit c = c >= '0' && c <= '9'

let op_add = 0 and op_sub = 1 and op_mul = 2 and op_div = 3
and op_floor_div = 4 and op_mod = 5 and op_pow = 6 and op_eq = 7
and op_ne = 8 and op_lt = 9 and op_gt = 10 and op_le = 11
and op_ge = 12 and op_and = 13 and op_or = 14

let op_name = function
  | 0 -> "+" | 1 -> "-" | 2 -> "*" | 3 -> "/" | 4 -> "//"
  | 5 -> "%" | 6 -> "**" | 7 -> "==" | 8 -> "!=" | 9 -> "<"
  | 10 -> ">" | 11 -> "<=" | 12 -> ">=" | 13 -> "and" | _ -> "or"

let sym_op s lo hi =
  let rec go k =
    if k > hi then None
    else if op_name k = s then Some k else go (k + 1) in
  go lo

let lex src =
  let n = String.length src in
  let i = ref (if n >= 3 && src.[0] = '\xef' && src.[1] = '\xbb'
                && src.[2] = '\xbf' then 3 else 0) in
  let line = ref 1 and ls = ref !i and depth = ref 0 in
  let out = ref [] in
  let endp = ref (pos 1 1) and openp = ref ('(', pos 1 1) in
  let push t col = out := { t; line = !line; col } :: !out in
  while !i < n do
    let col = !i - !ls + 1 in
    if !i > 0 && src.[!i - 1] > ' ' then endp := pos !line col;
    let c = src.[!i] in
    if c = '#' then
      while !i < n && src.[!i] <> '\n' do incr i done
    else if c = '\n' then begin
      if !depth <= 0 then push Nl col;
      incr line; incr i; ls := !i
    end else if c = ' ' || c = '\t' || c = '\r' || c = ';' then begin
      if c = ';' && !depth <= 0 then push Nl col;
      incr i
    end else if is_digit c
                || (c = '.' && !i + 1 < n && is_digit src.[!i + 1]) then begin
      let s = !i in
      while !i < n && (is_digit src.[!i] || src.[!i] = '.') do incr i done;
      if !i < n && (src.[!i] = 'e' || src.[!i] = 'E') then begin
        let save = !i in incr i;
        if !i < n && (src.[!i] = '-' || src.[!i] = '+') then incr i;
        if !i < n && is_digit src.[!i] then
          while !i < n && is_digit src.[!i] do incr i done
        else i := save
      end;
      let text = String.sub src s (!i - s) in
      (match float_of_string_opt text with
       | Some v -> push (Num v) col
       | None -> fail (Printf.sprintf "%s: bad number '%s'"
                         (pos_str (pos !line col)) text))
    end else if is_id_start c then begin
      let s = !i in
      while !i < n && (is_id_start src.[!i] || is_digit src.[!i]) do
        incr i done;
      push (Id (String.sub src s (!i - s))) col
    end else if c = '"' || c = '\'' then begin
      let q = c and sl = !line in
      incr i; let s = !i in
      while !i < n && src.[!i] <> q do
        if src.[!i] = '\n' then begin incr line; ls := !i + 1 end;
        incr i
      done;
      if !i >= n then
        fail (Printf.sprintf "%s: unterminated string"
                (pos_str (pos sl col)));
      push (Str (String.sub src s (!i - s))) col;
      incr i
    end else begin
      let two = if !i + 2 <= n then String.sub src !i 2 else "" in
      if String.length two = 2
         && sym_op two op_floor_div op_ge <> None then begin
        push (Sym two) col; i := !i + 2
      end else begin
        if c = '(' || c = '[' || c = '{' then begin
          if !depth = 0 then openp := (c, pos !line col);
          incr depth
        end;
        if c = ')' || c = ']' || c = '}' then decr depth;
        let e = ref (!i + 1) in
        while !e < n && Char.code src.[!e] land 0xc0 = 0x80 do incr e done;
        let one = String.sub src !i (!e - !i) in
        if String.length one = 1
           && String.contains "+-*/%()[]{},=|:<>." one.[0] then begin
          push (Sym one) col; incr i
        end else
          fail (Printf.sprintf "%s: unexpected character '%s'"
                  (pos_str (pos !line col)) one)
      end
    end
  done;
  if !depth > 0 then begin
    let (c, at) = !openp in
    let close = if c = '(' then ')' else if c = '[' then ']' else '}' in
    fail (Printf.sprintf "%s: missing '%c' for the '%c' at %s"
            (pos_str !endp) close c (pos_str at))
  end;
  let toks = List.rev ({ t = Eof; line = !endp.line; col = !endp.col }
                       :: { t = Nl; line = !endp.line; col = !endp.col }
                       :: !out) in
  (* Join lines: a line starting with '|' continues the previous
     one, and so does a line after one ending with '|' or an op. *)
  let sym_is t c = match t with Sym s -> s = String.make 1 c | _ -> false in
  let rec join acc = function
    | [] -> List.rev acc
    | ({ t = Nl; _ } as t) :: rest ->
      let rec skip = function
        | { t = Nl; _ } :: r -> skip r | r -> r in
      let rest' = skip rest in
      let next_pipe = match rest' with
        | x :: _ -> sym_is x.t '|' | [] -> false in
      let prev_cont = match acc with
        | [] -> true
        | p :: _ -> (match p.t with
            | Sym s -> String.length s = 1
                       && String.contains "|+-*/=" s.[0]
            | _ -> false) in
      if next_pipe || prev_cont then join acc rest'
      else join (t :: acc) rest'
    | t :: rest -> join (t :: acc) rest in
  join [] toks

(* ---------------------------------------------------------------- parser *)

type kwarg = string * bool * expr
and expr =
  | ENum of float
  | EStr of string
  | EName of string
  | EList of expr list
  | EComp of expr * string list * expr * expr option
  | EFlat of expr
  | EBin of int * expr * expr * pos
  | ENeg of expr
  | ENot of expr
  | ECall of string * expr list * kwarg list * pos
  | EIndex of expr * expr
  | ECond of expr * expr * expr

type func = { fname : string;
              params : (string * expr option) list;
              body : expr }
type stmt =
  | SAssign of string * expr * int
  | SDef of func
  | SExpr of expr * int

let aliases =
  " thickness:thick width:thick radius:r segments:segs sides:segs \
    rotate:rot center:at at:center height:h len:h length:h width:w \
    r:w radius:w x:sx w:sx width:sx y:sy d:sy depth:sy z:sz h:sz \
    height:sz thickness:t wall:t count:n major:R minor:r \
    points:pts points:path pts:path points:profile pts:profile \
    r_out:ro outer:ro r_in:ri inner:ri r_bot:r0 r_bottom:r0 \
    r_top:r1 subdivisions:subdiv level:subdiv levels:subdiv \
    level:levels n:levels m:metallic r:roughness \
    emissive_strength:emission_strength opacity:alpha a:alpha \
    grid:rows points:rows pts:rows closed:wrap_u z:teeth n:teeth \
    m:module pa:pressure_angle bore_r:bore r_min:r_minor \
    r_in:r_minor r0:r_minor r:r_minor r_maj:r_major r_out:r_major \
    r1:r_major p:pitch n:turns p:part tag:name amount:amt r:r0 \
    r:ro rough:roughness target:look position:at pos:at \
    energy:power intensity:power deg:degree pts:points len:length \
    l:length w:width sides:n profile:points delta:d dist:d \
    distance:d distance:dist other:b other:tool b:tool k:r \
    size:voxel_size tol:weld_tol amp:amount moving:a part:a \
    obstacle:b pivot:origin at:origin angle:deg max_deg:deg "

let has_sub s sub =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n
    && (String.sub s i m = sub || go (i + 1)) in
  m = 0 || go 0

type parser = { toks : token array; mutable ppos : int;
                mutable depth : int; mutable err : string option }

let parse src =
  let toks = Array.of_list (lex src) in
  let p = { toks; ppos = 0; depth = 0; err = None } in
  let peek () = p.toks.(p.ppos).t in
  let peek_at k =
    p.toks.(min (p.ppos + k) (Array.length p.toks - 1)).t in
  let at () = let t = p.toks.(p.ppos) in pos t.line t.col in
  let line () = p.toks.(p.ppos).line in
  let step () =
    if p.ppos + 1 < Array.length p.toks then p.ppos <- p.ppos + 1 in
  let next () = let t = peek () in step (); t in
  let sym_is t c = match t with Sym s -> s = String.make 1 c | _ -> false in
  let is_sym c = sym_is (peek ()) c in
  let is_id s = match peek () with Id x -> x = s | _ -> false in
  let skip c = if is_sym c then (step (); true) else false in
  let explain e =
    let i = ref (max 0 (p.ppos - 1)) in
    while !i > 0 && p.toks.(!i - 1).t <> Nl do decr i done;
    match p.toks.(!i).t with
    | Id w when List.mem w ["for";"if";"while";"import";"from";
                            "return";"def"] ->
      e ^ "; there are no blocks or imports: use \
           [f(i) for i in range(n)], a if c else b, def f(x) = expr"
    | _ -> e in
  let fail_at e =
    if p.err = None then p.err <- Some (explain e);
    p.ppos <- Array.length p.toks - 1; ENum 0. in
  let enter () =
    if p.depth > 200 then
      (ignore (fail_at (pos_str (at ()) ^ ": recursion too deep")); false)
    else (p.depth <- p.depth + 1; true) in
  let expect c =
    if not (skip c) then
      ignore (fail_at (Printf.sprintf "%s: expected '%c', found %s"
                         (pos_str (at ())) c (tok_text (peek ())))) in
  let goes_on c = not (is_sym c) && p.err = None in
  let name ln what =
    match next () with
    | Id s -> s
    | t -> let where = if ln > 0 then "line " ^ string_of_int ln
                        else pos_str (at ()) in
           ignore (fail_at (where ^ what ^ tok_text t)); "" in
  let key () =
    if not (sym_is (peek_at 1) '=') then None
    else match peek () with
      | Id _ -> let n = name 0 "" in step (); Some n
      | _ -> None in
  let rec expr () =
    if not (enter ()) then ENum 0.
    else begin
      let lhs = ref (cond ()) in
      while skip '|' do
        let a = at () in
        let n = name 0 ": expected an operation after '|', found " in
        let args = ref [!lhs] and kwargs = ref [] in
        if is_sym '(' then call_args args kwargs;
        lhs := ECall (n, !args, !kwargs, a)
      done;
      p.depth <- p.depth - 1; !lhs
    end
  and cond () =
    let a = binary 0 in
    if not (is_id "if") then a
    else begin
      step ();
      let c = binary 0 in
      if not (is_id "else") then fail_at (pos_str (at ()) ^ ": expected else")
      else begin step (); ECond (c, a, deeper 0) end
    end
  and deeper k =
    if not (enter ()) then ENum 0.
    else begin
      let a = if k = 0 then cond () else binary k in
      p.depth <- p.depth - 1; a
    end
  and binary k =
    if k = 2 && is_id "not" then (step (); ENot (deeper 2))
    else if k >= 6 then begin
      if skip '-' then ENeg (deeper 6)
      else if skip '+' then deeper 6
      else begin
        let a = postfix () in
        match peek () with
        | Sym "**" -> let atp = at () in step ();
                      EBin (op_pow, a, deeper 6, atp)
        | _ -> a
      end
    end else begin
      let a = ref (binary (k + 1)) in
      let rec loop () =
        let op = match k with
          | 0 when is_id "or" -> Some op_or
          | 1 when is_id "and" -> Some op_and
          | 3 -> (match peek () with
                  | Sym s -> sym_op s op_eq op_ge | _ -> None)
          | 4 -> (match peek () with
                  | Sym s -> sym_op s op_add op_sub | _ -> None)
          | 5 -> (match peek () with
                  | Sym s -> sym_op s op_mul op_mod | _ -> None)
          | _ -> None in
        match op with
        | None -> !a
        | Some op ->
          let atp = at () in step ();
          let b = binary (k + 1) in
          a := EBin (op, !a, b, atp);
          if k = 3 then !a else loop () in
      loop ()
    end
  and postfix () =
    let a = ref (atom ()) in
    while skip '[' do
      let i = expr () in expect ']'; a := EIndex (!a, i)
    done; !a
  and call_args args kwargs =
    expect '(';
    while goes_on ')' do
      match key () with
      | Some k ->
        let v = expr () in
        kwargs := !kwargs @ [(k, has_sub aliases (" " ^ k ^ ":"), v)];
        ignore (skip ',')
      | None ->
        args := !args @ [expr ()];
        if not (skip ',') && goes_on ')' then
          ignore (fail_at (Printf.sprintf
            "%s: expected ',' or ')' in call, found %s"
            (pos_str (at ())) (tok_text (peek ()))))
    done;
    expect ')'
  and items first c =
    let xs = ref [first] in
    while skip ',' && not (is_sym c) do xs := !xs @ [expr ()] done;
    expect c; EList !xs
  and atom () =
    let ln = line () and atp = at () in
    match next () with
    | Num v -> ENum v
    | Str s -> EStr s
    | Id n ->
      if not (is_sym '(') then EName n
      else begin
        let args = ref [] and kwargs = ref [] in
        call_args args kwargs; ECall (n, !args, !kwargs, atp)
      end
    | t ->
      let round = sym_is t '(' in
      if not round && not (sym_is t '[') then
        fail_at (pos_str atp ^ ": unexpected " ^ tok_text t)
      else begin
        let close = if round then ')' else ']' in
        if skip close then EList []
        else begin
          let first = expr () in
          if round && skip close then first
          else if round || not (is_id "for") then items first close
          else comprehension first ln
        end
      end
  and comprehension first ln =
    let clauses = ref [] in
    while is_id "for" do
      step ();
      let vars = ref [] in
      let paren = skip '(' in
      let rec vloop () =
        vars := !vars @ [name ln ": bad loop variable "];
        if skip ',' && not (paren && is_sym ')') then vloop () in
      vloop ();
      if paren then expect ')';
      if not (is_id "in") then
        ignore (fail_at (Printf.sprintf "line %d: expected 'in'" ln));
      step ();
      let iter = binary 0 in
      let filt = if is_id "if" then (step (); Some (binary 0)) else None in
      clauses := !clauses @ [(!vars, iter, filt)]
    done;
    expect ']';
    let body = ref first and inner = ref true in
    List.iter (fun (vars, iter, filt) ->
      let comp = EComp (!body, vars, iter, filt) in
      body := if !inner then comp else EFlat comp;
      inner := false) (List.rev !clauses);
    !body in
  let claim ln =
    let atp = at () in step ();
    let e = expr () in
    let (args, op) = match e with
      | EBin (op, x, y, _) when op >= op_eq && op <= op_ge ->
        ([x; y], op)
      | _ -> ([e; ENum 0.], op_ne) in
    let args = args @ [ENum (float_of_int op)] in
    let args = if skip ',' then args @ [expr ()] else args in
    SExpr (ECall ("assert", args, [], atp), ln) in
  let stmt () =
    let ln = line () in
    if is_id "def" then begin
      step ();
      let n = name ln ": expected a name after def, found " in
      expect '(';
      let params = ref [] in
      while goes_on ')' do
        let pn = name ln ": bad parameter " in
        let dflt = if skip '=' then Some (expr ()) else None in
        params := !params @ [(pn, dflt)];
        ignore (skip ',')
      done;
      expect ')';
      if not (skip ':') then expect '=';
      SDef { fname = n; params = !params; body = expr () }
    end else if is_id "assert" && not (sym_is (peek_at 1) '=') then
      claim ln
    else match key () with
      | Some n -> SAssign (n, expr (), ln)
      | None -> SExpr (expr (), ln) in
  let rec program acc =
    while peek () = Nl do step () done;
    if peek () = Eof then List.rev acc
    else begin
      let s = stmt () in
      if peek () <> Nl && peek () <> Eof then
        ignore (fail_at (pos_str (at ()) ^ ": unexpected "
                         ^ tok_text (peek ())));
      program (s :: acc)
    end in
  let out = program [] in
  match p.err with Some e -> fail e | None -> out

let reads e n =
  let rec go = function
    | ENum _ -> false
    | EStr s -> has_sub s n
    | EName s -> s = n
    | EList xs -> List.exists go xs
    | EComp (a, _, b, c) -> go a || go b
                            || (match c with Some x -> go x | None -> false)
    | EFlat a | ENeg a | ENot a -> go a
    | EBin (_, a, b, _) | EIndex (a, b) -> go a || go b
    | ECall (_, args, kwargs, _) ->
      List.exists go args || List.exists (fun (_, _, v) -> go v) kwargs
    | ECond (a, b, c) -> go a || go b || go c in
  go e

(* ---------------------------------------------------------------- values *)

type value =
  | VNum of float
  | VStr of string
  | VList of value list
  | VMesh of Mesh.mesh
  | VSym of string
  | VRig of string list
  | VNone

let kind = function
  | VNum _ -> "number" | VStr _ -> "string" | VList _ -> "list"
  | VMesh _ -> "mesh" | VSym _ -> "name" | VRig _ -> "skeleton"
  | VNone -> "none"

let is_false s = s = "false" || s = "False"
let is_true s = s = "true" || s = "True"
let truthy = function
  | VNum n -> n <> 0.
  | VStr s -> s <> ""
  | VList l -> l <> []
  | VMesh _ | VRig _ -> true
  | VSym s -> not (is_false s)
  | VNone -> false

let fmt_num v =
  if v = floor v && abs_float v < 1e15
  then string_of_int (int_of_float v)
  else begin
    let s = Printf.sprintf "%.10g" v in s
  end

let rec show = function
  | VNum n -> fmt_num n
  | VStr s | VSym s -> s
  | VNone -> "none"
  | VRig names -> String.concat "" (List.map (fun n -> "\n " ^ n) names)
  | VMesh m -> Printf.sprintf "<mesh V=%d F=%d>"
                 (Array.length m.Mesh.verts) (List.length m.Mesh.faces)
  | VList xs -> "[" ^ String.concat ", " (List.map show xs) ^ "]"

let v3val p = VList [VNum p.x; VNum p.y; VNum p.z]
let pair a b = VList [a; b]

let words =
  " vertical horizontal top_rim bottom_rim outer_rim rim rims \
    convex sharp seam cut_rim boundary all top bottom front back \
    left right sides side x y z min center mid max true True \
    false False "
let among w s = has_sub s (" " ^ w ^ " ")

let units =
  " m meter meters metre metres mm millimeter millimeters \
    millimetre millimetres cm centimeter centimeters centimetre \
    centimetres um micron microns micrometer micrometers \
    micrometre micrometres in inch inches ft foot feet "
let known_unit u =
  if among u units then u
  else fail ("unknown unit '" ^ u ^ "'")

let axis_index = function "x" | "X" -> 0 | "y" | "Y" -> 1 | _ -> 2
let once warn w = if not (List.mem w !warn) then warn := !warn @ [w]
let bool_num b = if b then 1. else 0.

let edits a b =
  let n = String.length a and m = String.length b in
  let d = Array.make_matrix (n + 1) (m + 1) 0 in
  for i = 0 to n do d.(i).(0) <- i done;
  for j = 0 to m do d.(0).(j) <- j done;
  for i = 1 to n do
    for j = 1 to m do
      let cost = if a.[i-1] = b.[j-1] then 0 else 1 in
      d.(i).(j) <- min (min (d.(i-1).(j) + 1) (d.(i).(j-1) + 1))
                       (d.(i-1).(j-1) + cost)
    done
  done; d.(n).(m)

let closest w word_list =
  let best = ref None in
  List.iter (fun x ->
    let e = edits w x in
    match !best with
    | Some (_, be) when be <= e -> ()
    | _ -> best := Some (x, e)) word_list;
  match !best with
  | Some (x, e) when e <= 3 -> Some x
  | _ -> None

let lin c =
  let f x = if x <= 0.04045 then x /. 12.92
            else ((x +. 0.055) /. 1.055) ** 2.4 in
  v3 (f c.x) (f c.y) (f c.z)

let hexd = function
  | '0'..'9' as c -> Some (Char.code c - Char.code '0')
  | 'a'..'f' as c -> Some (Char.code c - Char.code 'a' + 10)
  | 'A'..'F' as c -> Some (Char.code c - Char.code 'A' + 10)
  | _ -> None

let hex s =
  let s = if String.length s > 0 && s.[0] = '#'
          then String.sub s 1 (String.length s - 1) else s in
  let byte i = match hexd s.[i], hexd s.[i+1] with
    | Some a, Some b -> Some (float_of_int (a * 16 + b) /. 255.)
    | _ -> None in
  if String.length s = 6 then
    match byte 0, byte 2, byte 4 with
    | Some r, Some g, Some b -> Some (lin (v3 r g b))
    | _ -> None
  else if String.length s = 3 then
    match hexd s.[0], hexd s.[1], hexd s.[2] with
    | Some r, Some g, Some b ->
      Some (lin (v3 (float_of_int r /. 15.) (float_of_int g /. 15.)
                    (float_of_int b /. 15.)))
    | _ -> None
  else None

let to_v3 = function
  | VList [VNum x; VNum y; VNum z] -> Some (v3 x y z)
  | VList [VNum x; VNum y] -> Some (v3 x y 0.)
  | _ -> None

let to_pts3 = function
  | VList xs ->
    let rec go acc = function
      | [] -> Some (List.rev acc)
      | x :: r -> (match to_v3 x with
                   | Some p -> go (p :: acc) r | None -> None) in
    go [] xs
  | _ -> None

let to_pts2 = function
  | VList xs ->
    let rec go acc = function
      | [] -> Some (List.rev acc)
      | VList [VNum x; VNum y] :: r -> go ((x, y) :: acc) r
      | VList [VNum x; VNum y; _] :: r -> go ((x, y) :: acc) r
      | _ -> None in
    go [] xs
  | _ -> None

let colour = function
  | VStr s -> hex s
  | v -> to_v3 v

(* ---------------------------------------------------------------- scene *)

let l_point = 0 and l_spot = 1 and l_area = 2 and l_sun = 3

type light = { lkind : string; lpos : v3; ldir : v3; lcolor : v3;
               lpower : float; lradius : float; langle : float;
               lblend : float; lsize : float; lsize2 : float }
let sun_light dir color power radius =
  { lkind = "sun"; lpos = zero; ldir = dir; lcolor = color;
    lpower = power; lradius = radius; langle = 0.; lblend = 0.;
    lsize = 0.; lsize2 = 0. }
let light_ty l = match l.lkind with
  | "sun" | "directional" -> l_sun
  | "area" -> l_area | "spot" -> l_spot | _ -> l_point

type held = { mutable hlo : v3; mutable hhi : v3;
              mutable hgain : float; mutable hview : v3 }
let new_held () =
  { hlo = v3 1e300 1e300 1e300; hhi = v3 (-1e300) (-1e300) (-1e300);
    hgain = 0.; hview = zero }

type camera = { mutable cpos : v3; mutable ctarget : v3;
                mutable cup : v3; mutable cfov : float;
                mutable caperture : float; mutable cfocus : float;
                mutable cset : bool; mutable cortho : bool }
type world = { mutable wtop : v3; mutable whorizon : v3;
               mutable wbottom : v3; mutable wstrength : float;
               mutable wsky : bool; mutable wsun_dir : v3;
               mutable wsun_color : v3; mutable wsun_strength : float;
               mutable wsun_size : float; mutable wfog : float;
               mutable wfog_color : v3; mutable wfog_height : float;
               mutable wphysical : float; mutable wglow : v3;
               mutable wglow_height : float; mutable whdri : string;
               mutable whdri_rot : float; mutable wsweep : v3;
               mutable wroom : v3 }
type air = { mutable amuch : float; mutable asize : float;
             mutable arain : bool; mutable awind : v3;
             mutable agust : float; mutable alit : bool;
             mutable alow : float; mutable awet : float;
             mutable at : float; mutable afps : float;
             mutable aunit : float }
type render_settings = {
  mutable rwidth : int; mutable rheight : int; mutable rspp : int;
  mutable rbounces : int; mutable rdeep : bool;
  mutable rdenoise : bool; mutable rexposure : float;
  mutable rmeter : bool; mutable rshutter : float;
  mutable rground : bool; mutable rview : int;
  mutable rtonemap : int; mutable rthreads : int;
  mutable rstudio : bool; mutable rseed : int;
  mutable rclamp : float; mutable rbloom : float;
  mutable rround : float; mutable rlens : float;
  mutable rphoto : bool; mutable rframes : float;
  mutable rfps : float; mutable rtransparent : bool }
type clip = { clip_name : string; clip_secs : float;
              clip_loops : bool; mutable clip_at : int;
              mutable clip_n : int; mutable clip_speed : float;
              mutable clip_open : float }
let new_clip name secs loops =
  { clip_name = name; clip_secs = secs; clip_loops = loops;
    clip_at = 0; clip_n = 0; clip_speed = 0.; clip_open = 0. }
let clip_frames c fps = max (Float.round (c.clip_secs *. fps)) 1.

type scene = {
  mutable parts : (string * Mesh.mesh) list;
  mutable last : string;
  mutable lights : light list;
  camera : camera; world : world; air : air;
  render : render_settings;
  mutable units : string;
  mutable log : string list;
  mutable warn : string list;
  mutable default_smooth : float;
  mutable pivot_default : int;
  mutable tags : (string * string * v3) list;
  mutable used : string list;
  mutable tex : string list;
  mutable clips : clip list;
  mutable speed : float }

let new_scene () =
  { parts = []; last = ""; lights = [];
    camera = { cpos = v3 4. (-6.) 4.; ctarget = zero;
               cup = v3 0. 0. 1.; cfov = 40.; caperture = 0.;
               cfocus = 0.; cset = false; cortho = false };
    world = { wtop = v3 0.35 0.5 0.85; whorizon = v3 0.85 0.88 0.95;
              wbottom = v3 0.25 0.23 0.22; wstrength = 1.;
              wsky = true; wsun_dir = norm (v3 0.4 (-0.5) 0.75);
              wsun_color = v3 1. 0.95 0.88; wsun_strength = 0.;
              wsun_size = 2.; wfog = 0.; wfog_color = v3 0.8 0.85 0.9;
              wfog_height = 0.; wphysical = 0.; wglow = zero;
              wglow_height = 0.12; whdri = ""; whdri_rot = 0.;
              wsweep = zero; wroom = zero };
    air = { amuch = 0.; asize = 1.; arain = false; awind = zero;
            agust = 0.4; alit = false; alow = 0.; awet = 0.;
            at = 0.; afps = 0.; aunit = 1. };
    render = { rwidth = 640; rheight = 480; rspp = 32; rbounces = 6;
               rdeep = true; rdenoise = true; rexposure = 0.;
               rmeter = true; rshutter = 0.; rground = true;
               rview = 0; rtonemap = 0; rthreads = 0;
               rstudio = false; rseed = 1; rclamp = 10.;
               rbloom = -1.; rround = 0.; rlens = 0.;
               rphoto = false; rframes = 1.; rfps = 30.;
               rtransparent = false };
    units = "m"; log = []; warn = []; default_smooth = 0.;
    pivot_default = 0; tags = []; used = []; tex = [];
    clips = []; speed = 0. }

let scene_shown sc name = not (List.mem name sc.used)
let scene_part sc name = List.assoc_opt name sc.parts
let scene_set_part sc name m =
  sc.used <- List.filter (fun u -> u <> name) sc.used;
  sc.last <- name;
  if List.mem_assoc name sc.parts then
    sc.parts <- List.map (fun (n, old) ->
      if n = name then (n, m) else (n, old)) sc.parts
  else sc.parts <- sc.parts @ [(name, m)]
let scene_del_part sc name =
  sc.parts <- List.filter (fun (n, _) -> n <> name) sc.parts

(* ---------------------------------------------------------------- args *)

type args = { apos : value list;
              akw : (string * bool * value) list;
              afname : string;
              aasked : string list ref;
              aused : int list ref;
              anpos : int ref }

let make_args fname pos kw =
  { apos = pos; akw = kw; afname = fname;
    aasked = ref []; aused = ref []; anpos = ref 0 }

let alias_targets k =
  (* " a:b a:c " entries for key a *)
  let parts = String.split_on_char ' ' aliases in
  List.filter_map (fun e ->
    match String.split_on_char ':' e with
    | [a; b] when a = k -> Some b
    | _ -> None) parts

let arg_kw a name =
  a.aasked := name :: !(a.aasked);
  let rec find i = function
    | [] -> None
    | (k, _, v) :: r ->
      if k = name || List.mem name (alias_targets k) then begin
        a.aused := i :: !(a.aused); Some v
      end else find (i + 1) r in
  find 0 a.akw

let arg_get a i name =
  a.anpos := max !(a.anpos) (i + 1);
  match List.nth_opt a.apos i with
  | Some v -> Some v
  | None -> arg_kw a name

let missing a name =
  fail (Printf.sprintf "%s: missing %s" a.afname name)
let bad_arg a name what =
  fail (Printf.sprintf "%s: %s must be %s" a.afname name what)

let arg_num a i name dflt =
  match arg_get a i name with
  | Some (VNum x) -> x
  | Some v -> bad_arg a name ("a number, got a " ^ kind v)
  | None -> dflt
let arg_req a i name =
  match arg_get a i name with
  | Some (VNum x) -> x
  | Some v -> bad_arg a name ("a number, got a " ^ kind v)
  | None -> missing a name
let arg_str a i name dflt =
  match arg_get a i name with
  | Some (VStr s) | Some (VSym s) -> s
  | Some v -> bad_arg a name ("a string, got a " ^ kind v)
  | None -> dflt
let arg_bool a i name dflt =
  match arg_get a i name with
  | Some v -> truthy v
  | None -> dflt
let arg_vec3 a i name dflt =
  match arg_get a i name with
  | Some v -> (match to_v3 v with
               | Some p -> p
               | None -> bad_arg a name "a point (x,y,z)")
  | None -> dflt
let arg_mesh a i name =
  match arg_get a i name with
  | Some (VMesh m) -> m
  | Some v -> bad_arg a name ("a part, got a " ^ kind v)
  | None -> missing a name

let arg_finish a =
  let unused = List.filteri (fun i _ -> not (List.mem i !(a.aused)))
                 a.akw in
  match unused with
  | (k, _, _) :: _ ->
    let hint = match closest k !(a.aasked) with
      | Some c -> Printf.sprintf " (did you mean %s?)" c
      | None -> "" in
    fail (Printf.sprintf "%s: unknown argument %s%s" a.afname k hint)
  | [] ->
    if List.length a.apos > !(a.anpos) then
      fail (Printf.sprintf "%s: too many arguments" a.afname)

(* ---------------------------------------------------------------- binop *)

let list_index n len =
  let k = ref (int_of_float n) in
  if !k < 0 then k := !k + len;
  if !k < 0 || !k >= len then
    fail (Printf.sprintf "index %s out of range (length %d)"
            (fmt_num n) len);
  !k

let binop op a b =
  match a, b with
  | VNum x, VNum y ->
    VNum (match op with
      | 0 -> x +. y | 1 -> x -. y | 2 -> x *. y
      | 3 -> if y = 0. then fail "division by zero" else x /. y
      | 4 -> if y = 0. then fail "division by zero"
             else floor (x /. y)
      | 5 -> if y = 0. then fail "modulo by zero"
             else x -. y *. floor (x /. y)
      | 6 -> x ** y
      | 7 -> bool_num (x = y) | 8 -> bool_num (x <> y)
      | 9 -> bool_num (x < y) | 10 -> bool_num (x > y)
      | 11 -> bool_num (x <= y) | 12 -> bool_num (x >= y)
      | _ -> fail ("unknown operator " ^ op_name op))
  | VStr x, y when op = op_add -> VStr (x ^ show y)
  | x, VStr y when op = op_add -> VStr (show x ^ y)
  | VStr x, VStr y when op = op_eq || op = op_ne ->
    VNum (bool_num ((x = y) = (op = op_eq)))
  | VSym x, VSym y when op = op_eq -> VNum (bool_num (x = y))
  | VList x, VList y when op = op_add -> VList (x @ y)
  | VList x, VNum s when op = op_mul || op = op_div ->
    VList (List.map (function
      | VNum n -> VNum (if op = op_mul then n *. s else n /. s)
      | _ -> fail "vector arithmetic needs numbers") x)
  | VMesh x, VMesh y ->
    (match op with
     | 0 -> VMesh (Csg.boolean x y Csg.Union)
     | 1 -> VMesh (Csg.boolean x y Csg.Subtract)
     | 2 -> VMesh (Csg.boolean x y Csg.Intersect)
     | _ -> fail ("cannot apply " ^ op_name op ^ " to meshes"))
  | _ -> fail (Printf.sprintf "cannot apply '%s' to a %s and a %s"
                 (op_name op) (kind a) (kind b))

let unit_arg name x =
  if not (abs_float x <= 1. +. 1e-9) then
    fail (name ^ ": argument must be between -1 and 1");
  max (-1.) (min 1. x)

let rec between a b k =
  match a, b with
  | VNum x, VNum y -> VNum (x +. (y -. x) *. k)
  | VList x, VList y when List.length x = List.length y ->
    VList (List.map2 (fun u v -> between u v k) x y)
  | _ -> fail "lerp needs numbers or lists alike"

let nurbs c w degree segs =
  let spans = List.length c - degree in
  let knot i = max 0. (min (float_of_int spans)
                           (float_of_int i -. float_of_int degree)) in
  let ca = Array.of_list c and wa = Array.of_list w in
  List.init (segs + 1) (fun i ->
    let u = float_of_int i *. float_of_int spans /. float_of_int segs in
    let first = min (int_of_float u) (spans - 1) in
    let p = Array.init (degree + 1)
              (fun j -> (ca.(first + j), wa.(first + j))) in
    for left = degree downto 1 do
      for j = 0 to left - 1 do
        let (a, wa') = p.(j) and (b, wb) = p.(j + 1) in
        let lo = knot (first + j + degree - left + 1) in
        let t = (u -. lo) /. (knot (first + j + degree + 1) -. lo) in
        let wt = wa' +. (wb -. wa') *. t in
        p.(j) <- (lerp a b (t *. wb /. wt), wt)
      done
    done;
    fst p.(0))

let rand i seed =
  let h = ref (Int64.of_float i) in
  h := Int64.mul !h 6364136223846793005L;
  h := Int64.add !h (Int64.mul (Int64.of_float seed)
                       1442695040888963407L);
  h := Int64.logxor !h (Int64.shift_right_logical !h 33);
  float_of_int (Int64.to_int (Int64.logand !h 0xffffffL))
  /. 16777216.

(* ---------------------------------------------------------------- interp *)

type interp = {
  mutable scene : scene;
  mutable vars : (string * value) list;
  mutable funcs : func list;
  mutable depth : int;
  mutable line : int;
  mutable strict : bool;
  mutable time : float * float * float;
  mutable held : held;
  mutable handler : (interp -> string -> args -> value option) option;
  mutable missing_assets : (string * int) list }

let new_interp () =
  { scene = new_scene (); vars = []; funcs = []; depth = 0;
    line = 0; strict = true; time = (0., 1., 30.);
    held = new_held (); handler = None; missing_assets = [] }

let lookup it n = List.assoc_opt n it.vars
let set_var it n v =
  it.vars <- (n, v) :: List.remove_assoc n it.vars

let rotate_mesh (m : Mesh.mesh) (rx, ry, rz) =
  let d = pi /. 180. in
  let rot p =
    let (x, y, z) = (p.x, p.y, p.z) in
    let (y, z) = (y *. cos (rx *. d) -. z *. sin (rx *. d),
                  y *. sin (rx *. d) +. z *. cos (rx *. d)) in
    let (x, z) = (x *. cos (ry *. d) +. z *. sin (ry *. d),
                  -.x *. sin (ry *. d) +. z *. cos (ry *. d)) in
    let (x, y) = (x *. cos (rz *. d) -. y *. sin (rz *. d),
                  x *. sin (rz *. d) +. y *. cos (rz *. d)) in
    v3 x y z in
  { m with Mesh.verts = Array.map rot m.Mesh.verts }

let scale_mesh (m : Mesh.mesh) (sx, sy, sz) =
  Mesh.orient { m with Mesh.verts = Array.map
    (fun p -> v3 (p.x *. sx) (p.y *. sy) (p.z *. sz)) m.Mesh.verts }

let place a m =
  let m = match arg_get a 99 "rot" with
    | Some v -> (match to_v3 v with
                 | Some r -> rotate_mesh m (r.x, r.y, r.z)
                 | None -> (match v with
                     | VNum z -> rotate_mesh m (0., 0., z)
                     | _ -> m))
    | None -> m in
  let m = match arg_get a 99 "axis" with
    | Some (VSym "x") | Some (VStr "x") -> rotate_mesh m (0., 90., 0.)
    | Some (VSym "y") | Some (VStr "y") -> rotate_mesh m (90., 0., 0.)
    | _ -> m in
  match arg_get a 99 "at" with
  | Some (VList pts) when pts <> []
      && (match List.hd pts with VList _ -> true | _ -> false) ->
    List.fold_left (fun acc p ->
      match to_v3 p with
      | Some o -> Mesh.append acc (Mesh.translate m o)
      | None -> acc) Mesh.empty pts
  | Some v -> (match to_v3 v with
               | Some o -> Mesh.translate m o | None -> m)
  | None ->
    (match arg_get a 99 "z0" with
     | Some (VNum z0) ->
       let (lo, _) = Mesh.bbox m in
       Mesh.translate m (v3 0. 0. (z0 -. lo.z))
     | _ -> m)

let segs_of a dflt =
  let s = int_of_float (arg_num a 99 "segs" dflt) in
  max 3 (min 4096 s)

let primitive name a =
  let pos_num i n dflt =
    let x = arg_num a i n dflt in
    if x <= 0. then fail (name ^ ": sizes must be positive"); x in
  let m = match name with
    | "box" | "cube" ->
      let sx = pos_num 0 "sx" 1. in
      let sy = pos_num 1 "sy" sx in
      let sz = pos_num 2 "sz" sy in
      Mesh.make_box sx sy sz
    | "cyl" | "cylinder" ->
      let r = pos_num 0 "r" 0.5 and h = pos_num 1 "h" 1. in
      Mesh.make_cyl r h (segs_of a 32.)
    | "cone" ->
      let r0 = arg_num a 0 "r0" 0.5 and r1 = arg_num a 1 "r1" 0. in
      let h = pos_num 2 "h" 1. in
      Mesh.make_cone r0 r1 h (segs_of a 32.)
    | "sphere" | "uvsphere" ->
      let r = pos_num 0 "r" 0.5 in
      let segs = segs_of a 32. in
      let rings = max 12 (segs / 2) in
      let prof = List.init (rings + 1) (fun i ->
        let t = -.pi /. 2. +. pi *. float_of_int i
                /. float_of_int rings in
        (r *. cos t, r *. sin t)) in
      Mesh.revolve prof segs 0.
    | "torus" ->
      let big = pos_num 0 "R" 1. and r = pos_num 1 "r" 0.25 in
      Mesh.make_torus big r (segs_of a 32.)
        (int_of_float (arg_num a 99 "rings" 16.))
    | "pipe" | "tube_cyl" ->
      let ro = pos_num 0 "ro" 0.5 and ri = arg_num a 1 "ri" 0.25 in
      let h = pos_num 2 "h" 1. in
      if ri >= ro then fail "pipe: ri must be less than ro";
      Mesh.make_pipe ro ri h (segs_of a 32.)
    | "polygon" | "ngon" | "prism" ->
      let n = int_of_float (arg_num a 0 "n" 6.) in
      let r = pos_num 1 "r" 0.5 and h = pos_num 2 "h" 1. in
      Mesh.make_polygon n r h
    | "plane" ->
      let sx = pos_num 0 "sx" 1. in let sy = pos_num 1 "sy" sx in
      Mesh.make_box sx sy (arg_num a 99 "t" 0.001)
    | "revolve" | "lathe" ->
      (match arg_get a 0 "profile" with
       | Some v -> (match to_pts2 v with
           | Some prof -> Mesh.revolve prof (segs_of a 32.) 0.
           | None -> bad_arg a "profile" "a list of (r,z) points")
       | None -> missing a "profile")
    | "extrude2d" ->
      (match arg_get a 0 "points" with
       | Some v -> (match to_pts2 v with
           | Some pts ->
             let (z0, z1) = match a.apos with
               | [_; VNum h] -> (0., h)
               | [_; VNum z0; VNum z1] -> (z0, z1)
               | _ -> (0., arg_num a 1 "h" 1.) in
             Mesh.extrude pts z0 z1
           | None -> bad_arg a "points" "a list of (x,y) points")
       | None -> missing a "points")
    | "tube" ->
      (match arg_get a 0 "path" with
       | Some v -> (match to_pts3 v with
           | Some pts ->
             let radii = match arg_get a 1 "r" with
               | Some (VNum r) -> List.map (fun _ -> r) pts
               | Some (VList rs) ->
                 List.map (function VNum r -> r | _ -> 0.1) rs
               | _ -> List.map (fun _ -> 0.1) pts in
             Mesh.tube pts radii (segs_of a 12.)
           | None -> bad_arg a "path" "a list of points")
       | None -> missing a "path")
    | "loft" ->
      (match arg_get a 0 "rings" with
       | Some (VList rings) ->
         Mesh.loft (List.filter_map to_pts3 rings)
       | _ -> missing a "rings")
    | _ -> fail ("unknown primitive " ^ name) in
  VMesh (place a m)

let math_names =
  ["sqrt";"sin";"cos";"tan";"asin";"acos";"atan";"abs";"floor";
   "ceil";"round";"radians";"rad";"degrees";"deg";"exp";"log";
   "int";"ease";"float";"atan2";"pow";"rand";"lerp";"clamp";
   "min";"max";"len";"sum";"range";"linspace";"resample";
   "spline";"bezier";"str";"zip";"keys";"nurbs";"bspline";"noise"]

let shaped how x =
  match how with
  | "smooth" -> x *. x *. (3. -. 2. *. x)
  | "linear" -> x
  | "hold" -> if x < 1. then 0. else 1.
  | "in" -> x *. x
  | "out" -> 1. -. (1. -. x) *. (1. -. x)
  | "bounce" ->
    let x = max 0. (min 1. x) in
    if x < 0.5 then 2. *. x *. x else 1. -. 2. *. (1. -. x) *. (1. -. x)
  | "spring" -> 1. -. cos (x *. pi) *. exp (-.3. *. x)
  | _ -> fail ("easing '" ^ how
               ^ "' is not one of smooth, linear, hold, in, out, \
                  bounce, spring")

let math_fn name a =
  let x () = arg_req a 0 "x" in
  let num r = Some (VNum r) in
  match name with
  | "sqrt" -> let v = x () in
              if v < 0. then fail "sqrt of a negative number";
              num (sqrt v)
  | "sin" -> num (sin (x ())) | "cos" -> num (cos (x ()))
  | "tan" -> num (tan (x ()))
  | "asin" -> num (asin (unit_arg name (x ())))
  | "acos" -> num (acos (unit_arg name (x ())))
  | "atan" -> num (atan (x ()))
  | "abs" -> num (abs_float (x ()))
  | "floor" -> num (floor (x ())) | "ceil" -> num (ceil (x ()))
  | "round" -> num (Float.round (x ()))
  | "radians" | "rad" -> num (x () *. pi /. 180.)
  | "degrees" | "deg" -> num (x () *. 180. /. pi)
  | "exp" -> num (exp (x ())) | "log" -> num (log (x ()))
  | "int" -> num (Float.trunc (x ()))
  | "float" -> num (x ())
  | "ease" -> num (shaped (arg_str a 1 "how" "smooth") (x ()))
  | "atan2" -> num (atan2 (arg_req a 0 "y") (arg_req a 1 "x"))
  | "pow" -> num (arg_req a 0 "x" ** arg_req a 1 "y")
  | "rand" ->
    let i = arg_req a 0 "i" and sd = arg_num a 1 "seed" 0. in
    if i <> floor i || sd <> floor sd
       || max (abs_float i) (abs_float sd) > 4294967296. then
      fail "rand: i and seed must be whole numbers from -2^32 to 2^32";
    num (rand i sd)
  | "lerp" ->
    (match arg_get a 0 "a", arg_get a 1 "b" with
     | Some u, Some v -> Some (between u v (arg_req a 2 "x"))
     | _ -> missing a "a")
  | "clamp" ->
    num (max (arg_req a 1 "lo") (min (arg_req a 2 "hi") (x ())))
  | "min" | "max" ->
    let xs = match a.apos with [VList v] -> v | all -> all in
    (match xs with
     | [] -> fail (name ^ " of nothing")
     | _ ->
       let vals = List.map (function
         | VNum v -> v | _ -> fail (name ^ " needs numbers")) xs in
       num (List.fold_left (if name = "min" then min else max)
              (List.hd vals) vals))
  | "len" ->
    (match a.apos with
     | VList v :: _ -> num (float_of_int (List.length v))
     | VStr s :: _ -> num (float_of_int (String.length s))
     | _ -> fail "len needs a list or a string")
  | "sum" ->
    (match a.apos with
     | VList v :: _ ->
       num (List.fold_left (fun acc -> function
         | VNum n -> acc +. n | _ -> fail "sum needs numbers") 0. v)
     | _ -> fail "sum needs a list")
  | "range" ->
    let (lo, hi, step) =
      if List.length a.apos >= 2 then
        (arg_req a 0 "start", arg_req a 1 "stop",
         arg_num a 2 "step" 1.)
      else (0., arg_req a 0 "stop", 1.) in
    if step = 0. then fail "range step is zero";
    let out = ref [] and v = ref lo in
    while (step > 0. && !v < hi -. step *. 1e-9)
          || (step < 0. && !v > hi -. step *. 1e-9) do
      out := VNum !v :: !out; v := !v +. step;
      if List.length !out > 1_000_000 then fail "range too long"
    done;
    Some (VList (List.rev !out))
  | "linspace" ->
    let lo = arg_req a 0 "start" and hi = arg_req a 1 "stop" in
    let n = int_of_float (arg_num a 2 "n" 10.) in
    Some (VList (List.init n (fun i ->
      let t = if n > 1 then float_of_int i /. float_of_int (n - 1)
              else 0. in
      VNum (lo +. (hi -. lo) *. t))))
  | "str" ->
    Some (VStr (show (match a.apos with v :: _ -> v | [] -> VNone)))
  | "zip" ->
    (match a.apos with
     | VList xs :: VList ys :: _ ->
       let rec go acc = function
         | x :: xr, y :: yr -> go (pair x y :: acc) (xr, yr)
         | _ -> List.rev acc in
       Some (VList (go [] (xs, ys)))
     | _ -> fail "zip needs two lists")
  | "bezier" | "nurbs" | "bspline" ->
    (match arg_get a 0 "points" with
     | Some v -> (match to_pts3 v with
         | Some c when List.length c > 1 ->
           let most = List.length c - 1 in
           let (degree, segs) =
             if name = "bezier" then
               (most, int_of_float (arg_num a 1 "segs" 24.))
             else
               (int_of_float (arg_num a 1 "degree" 3.),
                int_of_float (arg_num a 2 "segs" 32.)) in
           let degree = max 1 (min most degree) in
           let w = match arg_kw a "weights" with
             | Some (VList ws) ->
               List.map (function VNum x -> x | _ -> 1.) ws
             | _ -> List.map (fun _ -> 1.) c in
           if List.length w <> List.length c
              || List.exists (fun x -> x <= 0.) w then
             bad_arg a "weights"
               "a list of positive numbers, one for each point";
           Some (VList (List.map v3val (nurbs c w degree segs)))
         | _ -> fail (name ^ ": needs 2 or more control points"))
     | None -> missing a "points")
  | "noise" ->
    let p = v3 (arg_req a 0 "x") (arg_num a 1 "y" 0.)
              (arg_num a 2 "z" 0.) in
    let seed = arg_num a 3 "seed" 0. in
    let h ix iy iz =
      rand (float_of_int (ix * 374761393 + iy * 668265263
                          + iz * 1274126177)) seed in
    let ix = floor p.x and iy = floor p.y and iz = floor p.z in
    let fx = p.x -. ix and fy = p.y -. iy and fz = p.z -. iz in
    let sm t = t *. t *. (3. -. 2. *. t) in
    let lerp1 u v t = u +. (v -. u) *. t in
    let c dx dy dz = h (int_of_float ix + dx) (int_of_float iy + dy)
                        (int_of_float iz + dz) in
    num (lerp1
      (lerp1 (lerp1 (c 0 0 0) (c 1 0 0) (sm fx))
             (lerp1 (c 0 1 0) (c 1 1 0) (sm fx)) (sm fy))
      (lerp1 (lerp1 (c 0 0 1) (c 1 0 1) (sm fx))
             (lerp1 (c 0 1 1) (c 1 1 1) (sm fx)) (sm fy)) (sm fz))
  | _ -> None

let primitive_names =
  ["box";"cube";"cyl";"cylinder";"cone";"sphere";"uvsphere";
   "torus";"pipe";"tube_cyl";"polygon";"ngon";"prism";"plane";
   "revolve";"lathe";"extrude2d";"tube";"loft"]

let rec eval it e =
  if it.depth > 500 then fail "recursion too deep";
  it.depth <- it.depth + 1;
  let r = (try eval_inner it e
           with exn -> it.depth <- it.depth - 1; raise exn) in
  it.depth <- it.depth - 1; r

and eval_inner it = function
  | ENum v -> VNum v
  | EStr s -> VStr s
  | EName n ->
    (match lookup it n with
     | Some v -> v
     | None ->
       if n = "pi" then VNum pi
       else if n = "t" then let (t, _, _) = it.time in VNum t
       else if among n words then VSym n
       else fail ("unknown name '" ^ n ^ "'"))
  | EList xs -> VList (List.map (eval it) xs)
  | EFlat e ->
    (match eval it e with
     | VList xs ->
       VList (List.concat_map (function VList ys -> ys | y -> [y]) xs)
     | v -> v)
  | EComp (body, vars, iter, filt) ->
    (match eval it iter with
     | VList items ->
       let saved = List.map (fun v -> (v, lookup it v)) vars in
       let out = ref [] in
       List.iter (fun item ->
         (match vars, item with
          | [v], _ -> set_var it v item
          | vs, VList xs ->
            List.iter2 (fun v x -> set_var it v x) vs
              (xs @ List.init (max 0 (List.length vs - List.length xs))
                      (fun _ -> VNone))
          | vs, _ -> List.iter (fun v -> set_var it v item) vs);
         let keep = match filt with
           | None -> true
           | Some f -> truthy (eval it f) in
         if keep then out := eval it body :: !out) items;
       List.iter (fun (v, old) ->
         match old with
         | Some x -> set_var it v x
         | None -> it.vars <- List.remove_assoc v it.vars) saved;
       VList (List.rev !out)
     | v -> fail ("cannot iterate over a " ^ kind v))
  | ENeg e ->
    (match eval it e with
     | VNum x -> VNum (-.x)
     | VList xs -> VList (List.map (function
         | VNum x -> VNum (-.x)
         | _ -> fail "vector arithmetic needs numbers") xs)
     | v -> fail ("cannot negate a " ^ kind v))
  | ENot e -> VNum (bool_num (not (truthy (eval it e))))
  | EBin (op, a, b, _) when op = op_and ->
    if truthy (eval it a) then VNum (bool_num (truthy (eval it b)))
    else VNum 0.
  | EBin (op, a, b, _) when op = op_or ->
    if truthy (eval it a) then VNum 1.
    else VNum (bool_num (truthy (eval it b)))
  | EBin (op, a, b, _) -> binop op (eval it a) (eval it b)
  | EIndex (a, i) ->
    (match eval it a, eval it i with
     | VList xs, VNum n -> List.nth xs (list_index n (List.length xs))
     | VStr s, VNum n ->
       VStr (String.make 1 s.[list_index n (String.length s)])
     | v, _ -> fail ("cannot index a " ^ kind v))
  | ECond (c, a, b) -> if truthy (eval it c) then eval it a else eval it b
  | ECall (name, arg_exprs, kw_exprs, atp) ->
    let pos = List.map (eval it) arg_exprs in
    let kw = List.map (fun (k, al, v) -> (k, al, eval it v)) kw_exprs in
    let a = make_args name pos kw in
    (try call it name a
     with Fail msg ->
       if has_sub msg "line " then raise (Fail msg)
       else fail (pos_str atp ^ ": " ^ msg))

and call it name a =
  match List.find_opt (fun f -> f.fname = name) it.funcs with
  | Some f ->
    let saved = it.vars in
    List.iteri (fun i (pn, dflt) ->
      let v = match List.nth_opt a.apos i with
        | Some v -> v
        | None -> (match arg_kw a pn with
                   | Some v -> v
                   | None -> (match dflt with
                              | Some e -> eval it e
                              | None -> missing a pn)) in
      set_var it pn v) f.params;
    let r = eval it f.body in
    it.vars <- saved; r
  | None ->
    if List.mem name math_names then
      (match math_fn name a with
       | Some v -> v
       | None -> fail ("unknown function '" ^ name ^ "'"))
    else if List.mem name primitive_names then primitive name a
    else match name with
      | "move" | "translate" ->
        let m = arg_mesh a 0 "part" in
        let o = match a.apos with
          | _ :: VNum x :: VNum y :: VNum z :: _ -> v3 x y z
          | _ -> arg_vec3 a 1 "by" zero in
        VMesh (Mesh.translate m o)
      | "rot" | "rotate" ->
        let m = arg_mesh a 0 "part" in
        let r = match a.apos with
          | _ :: VNum x :: VNum y :: VNum z :: _ -> (x, y, z)
          | _ :: VNum z :: _ -> (0., 0., z)
          | _ -> let p = arg_vec3 a 1 "by" zero in (p.x, p.y, p.z) in
        VMesh (rotate_mesh m r)
      | "scale" ->
        let m = arg_mesh a 0 "part" in
        let s = match a.apos with
          | _ :: VNum x :: VNum y :: VNum z :: _ -> (x, y, z)
          | _ :: VNum x :: _ -> (x, x, x)
          | _ -> let p = arg_vec3 a 1 "by" (v3 1. 1. 1.) in
                 (p.x, p.y, p.z) in
        VMesh (scale_mesh m s)
      | "add" | "union" ->
        VMesh (Csg.boolean (arg_mesh a 0 "a") (arg_mesh a 1 "b")
                 Csg.Union)
      | "cut" | "subtract" | "difference" ->
        VMesh (Csg.boolean (arg_mesh a 0 "a") (arg_mesh a 1 "b")
                 Csg.Subtract)
      | "intersect" | "inter" ->
        VMesh (Csg.boolean (arg_mesh a 0 "a") (arg_mesh a 1 "b")
                 Csg.Intersect)
      | "join" | "group" ->
        let meshes = List.filter_map (function
          | VMesh m -> Some m
          | VList xs -> Some (List.fold_left (fun acc -> function
              | VMesh m -> Mesh.append acc m | _ -> acc)
              Mesh.empty xs)
          | _ -> None) a.apos in
        VMesh (List.fold_left Mesh.append Mesh.empty meshes)
      | "volume" -> VNum (Mesh.volume (arg_mesh a 0 "part"))
      | "bbox" ->
        let (lo, hi) = Mesh.bbox (arg_mesh a 0 "part") in
        VList [v3val lo; v3val hi]
      | "show" | "print" ->
        let s = String.concat " " (List.map show a.apos) in
        it.scene.log <- it.scene.log @ [s]; VStr s
      | "assert" ->
        let x = arg_num a 0 "x" 0. and y = arg_num a 1 "y" 0. in
        let op = int_of_float (arg_num a 2 "op" (float_of_int op_ne)) in
        let ok = match binop op (VNum x) (VNum y) with
          | VNum v -> v <> 0. | _ -> false in
        if not ok then
          fail (match a.apos with
            | _ :: _ :: _ :: VStr msg :: _ -> msg
            | _ -> Printf.sprintf "assert failed: %s %s %s"
                     (fmt_num x) (op_name op) (fmt_num y));
        VNone
      | "del" | "remove" ->
        scene_del_part it.scene (arg_str a 0 "name" ""); VNone
      | "units" | "unit" ->
        it.scene.units <- known_unit (arg_str a 0 "unit" "m"); VNone
      | "light" | "lamp" ->
        let l = { lkind = arg_str a 0 "kind" "point";
                  lpos = arg_vec3 a 99 "at" (v3 0. 0. 5.);
                  ldir = arg_vec3 a 99 "dir" (v3 0. 0. (-1.));
                  lcolor = (match arg_kw a "color" with
                            | Some v -> (match colour v with
                                         | Some c -> c
                                         | None -> v3 1. 1. 1.)
                            | None -> v3 1. 1. 1.);
                  lpower = arg_num a 99 "power" 1.;
                  lradius = arg_num a 99 "radius" 0.;
                  langle = arg_num a 99 "angle" 0.;
                  lblend = arg_num a 99 "blend" 0.;
                  lsize = arg_num a 99 "size" 0.;
                  lsize2 = arg_num a 99 "size2" 0. } in
        it.scene.lights <- it.scene.lights @ [l]; VNone
      | "camera" ->
        let c = it.scene.camera in
        c.cpos <- arg_vec3 a 0 "at" c.cpos;
        c.ctarget <- arg_vec3 a 99 "look" c.ctarget;
        c.cup <- arg_vec3 a 99 "up" c.cup;
        c.cfov <- arg_num a 99 "fov" c.cfov;
        c.caperture <- arg_num a 99 "aperture" c.caperture;
        c.cfocus <- arg_num a 99 "focus" c.cfocus;
        c.cortho <- arg_bool a 99 "ortho" c.cortho;
        c.cset <- true; VNone
      | "world" | "sky" ->
        let w = it.scene.world in
        w.wsky <- false;
        w.wstrength <- arg_num a 99 "strength" w.wstrength;
        w.wfog <- arg_num a 99 "fog" w.wfog;
        w.wphysical <- arg_num a 99 "physical" w.wphysical;
        w.whdri <- arg_str a 99 "hdri" w.whdri;
        w.whdri_rot <- arg_num a 99 "hdri_rot" w.whdri_rot;
        VNone
      | "render" | "settings" ->
        let r = it.scene.render in
        r.rwidth <- int_of_float (arg_num a 99 "width"
                                    (float_of_int r.rwidth));
        r.rheight <- int_of_float (arg_num a 99 "height"
                                     (float_of_int r.rheight));
        r.rspp <- int_of_float (arg_num a 99 "spp"
                                  (float_of_int r.rspp));
        r.rbounces <- int_of_float (arg_num a 99 "bounces"
                                      (float_of_int r.rbounces));
        r.rexposure <- arg_num a 99 "exposure" r.rexposure;
        r.rframes <- arg_num a 99 "frames" r.rframes;
        r.rfps <- arg_num a 99 "fps" r.rfps;
        VNone
      | _ ->
        (match it.handler with
         | Some h -> (match h it name a with
                      | Some v -> v
                      | None -> unknown_call name)
         | None -> unknown_call name)

and unknown_call name =
  let known = math_names @ primitive_names
    @ ["move";"rot";"scale";"add";"cut";"intersect";"join";
       "volume";"bbox";"show";"print";"assert";"del";"units";
       "light";"camera";"world";"render"] in
  let hint = match closest name known with
    | Some c -> " (did you mean " ^ c ^ "?)"
    | None -> "" in
  fail ("unknown function '" ^ name ^ "'" ^ hint)

let run it prog =
  List.iter (fun stmt ->
    match stmt with
    | SDef f ->
      it.funcs <- f :: List.filter (fun g -> g.fname <> f.fname)
                          it.funcs
    | SAssign (name, e, ln) ->
      it.line <- ln;
      let v = eval it e in
      set_var it name v;
      (match v with
       | VMesh m ->
         if String.length name = 0 || name.[0] <> '_' then
           scene_set_part it.scene name m
       | _ -> ())
    | SExpr (e, ln) ->
      it.line <- ln;
      (match eval it e with
       | VMesh m ->
         let name = if it.scene.last = "" then "part"
                    else it.scene.last in
         scene_set_part it.scene name m
       | _ -> ())) prog

let run_src it src = run it (parse src)

let reset it =
  let handler = it.handler and strict = it.strict in
  let held = it.held and time = it.time in
  it.scene <- new_scene (); it.vars <- []; it.funcs <- [];
  it.depth <- 0; it.line <- 0; it.handler <- handler;
  it.strict <- strict; it.held <- held; it.time <- time;
  it.missing_assets <- []
