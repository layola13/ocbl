(* text.ml — 1:1 counterpart of upstream bob src/text.rt (679 lines).
   Building strings piece by piece: [cat] makes one call per piece.
   Dependencies of the original (num::put_*, packed::MESSAGES,
   lang::unpacked) are inlined here so this module is self-contained;
   semantics follow the upstream text. *)

(* ---- pieces ---- *)

type word = string (* up to 16 nonzero ASCII chars, first = lowest byte *)
type tight = bytes (* byte <128 letter, >=128 stands for a pair *)
type packed = { src : string; off : int; len : int }
type words = string
type fail = words

type piece =
  | Str of string
  | Word of word
  | Tight of tight
  | Packed of packed
  | Real of float
  | Float of float
  | Usize of int
  | U32 of int32
  | U64 of int64
  | I64 of int64
  | I32 of int32
  | Bool of bool
  | Char of char
  | Fixed of float * int
  | Quoted of string * bool
  | Sep

let fail s : fail = s
let no_words () : words = ""
let st s = s

(* ---- Word ---- *)

let pack s : word =
  assert (String.length s <= 16);
  String.iter (fun c -> assert (c <> '\000' && Char.code c < 128)) s;
  s

let word_len (w : word) = String.length w
let word_byte (w : word) i = Char.code w.[i land 15]

let word_at (w : word) s i =
  let ok = ref true in
  for k = 0 to word_len w - 1 do
    if i + k >= String.length s || s.[i + k] <> w.[k] then ok := false
  done;
  !ok

let word_is w s = word_len w = String.length s && word_at w s 0

let word_within w s =
  let found = ref false in
  for i = 0 to String.length s - 1 do
    if word_at w s i then found := true
  done;
  !found

(* text held by [b]: nothing allocated beyond the substring *)
let word_on w (b : bytes) =
  Bytes.fill b 0 (Bytes.length b) '\000';
  Bytes.blit_string w 0 b 0 (min (word_len w) (Bytes.length b));
  Bytes.sub_string b 0 (min (word_len w) (Bytes.length b))

(* ---- Tight ---- *)

(* The pairs, which tools/text/pairs.py finds: byte 128+k is those at
   2k and 2k+1. Exact 256 bytes copied from upstream. *)
let pairs =
  Bytes.of_string
    "e t s , : orthiner\034:ond anara \133 s\129leesatensenoitou,\034almu\155\144edb\128\134\128\156\158ctp\141\140\139f nepesi{\034exe\130o postli \143ivdei\130o\164\134 \150\129\157\130\165\182amumur ()\131ro) ada\129emuncholtr..m\147\137\168(xe\139l \198. t= a\130ghn\185\136 \162\129\172\135acilwi\135g\209b--; bocofff\133geloy \132\183\137[\162t \178imkemo\138\128\188\204\217\136\235]a\161bie\131isn\184otpares\166tawn\146h\167\138\212t \163elf\213h\207"

(* [s] with its pairs replaced, in table order, and how long that is. *)
let squeeze s =
  let b = s in
  assert (String.length b <= 256);
  let a = Bytes.make 256 '\000' in
  let seen = Array.make 256 false in
  let n = ref 0 in
  while !n < String.length b && !n < 256 do
    assert (Char.code b.[!n] < 128);
    Bytes.set a !n b.[!n];
    seen.(Char.code b.[!n]) <- true;
    incr n
  done;
  for k = 0 to 127 do
    let x = Bytes.get pairs (k * 2) and y = Bytes.get pairs (k * 2 + 1) in
    if seen.(Char.code x) && seen.(Char.code y) then begin
      let i = ref 0 in
      while !i < 255 && !i + 1 < !n
            && not (Bytes.get a !i = x && Bytes.get a (!i + 1) = y) do
        incr i
      done;
      let to_ = ref !i in
      while !i < !n && !i < 256 && !to_ < 256 do
        Bytes.set a !to_ (Bytes.get a !i);
        if Bytes.get a !i = x && !i < 255 && !i + 1 < !n
           && Bytes.get a (!i + 1) = y then begin
          Bytes.set a !to_ (Char.chr (128 + k));
          seen.(128 + k) <- true;
          incr i
        end;
        incr i; incr to_
      done;
      n := !to_
    end
  done;
  (a, !n)

let first n (a : bytes) = Bytes.sub a 0 (min n 256)

let rec letter b out =
  if b < 128 then Buffer.add_char out (Char.chr b)
  else begin
    let k = b land 127 in
    letter (Char.code (Bytes.get pairs (k * 2))) out;
    letter (Char.code (Bytes.get pairs (k * 2 + 1))) out
  end

let tight_text (t : tight) =
  let out = Buffer.create 64 in
  Bytes.iter (fun c -> letter (Char.code c) out) t;
  Buffer.contents out

let tight_fail t : fail = fail (tight_text t)

(* ---- Packed messages ---- *)

(* Where message [s] is in [all], and above that how long it is:
   offset | length << 16. *)
let message_in all s =
  let i = ref 0 and k = ref 0 in
  while !k < String.length s do
    assert (!i < String.length all && !k < String.length all - !i);
    if all.[!i + !k] = s.[!k] then incr k else begin incr i; k := 0 end
  done;
  assert (!i < 1 lsl 16 && !k < 1 lsl 15);
  !i lor (!k lsl 16)

let packed_of_code src code =
  { src; off = code land 0xffff; len = code lsr 16 }

let packed_text p =
  if p.off + p.len <= String.length p.src
  then String.sub p.src p.off p.len else ""

let packed_fail p : fail = fail (packed_text p)

(* ---- numbers (num::put_* inlined) ---- *)

let put_digits n width out =
  (* n : int64 unsigned *)
  let buf = Bytes.make 20 '0' in
  let v = ref n and i = ref 20 in
  while (!v <> 0L || 20 - !i < width) && !i > 0 do
    decr i;
    Bytes.set buf !i
      (Char.chr (Char.code '0' + Int64.to_int (Int64.unsigned_rem !v 10L)));
    v := Int64.unsigned_div !v 10L
  done;
  Buffer.add_subbytes out buf !i (20 - !i)

let put_u64 n out = put_digits n 1 out

let put_i64 n out =
  if n < 0L then begin
    Buffer.add_char out '-';
    put_u64 (Int64.neg n) out (* unsigned_abs, incl. min_int *)
  end else put_u64 n out

(* Shortest round-trip decimal, Rust Display style: never exponent. *)
let put_f64 x out =
  if Float.is_nan x then Buffer.add_string out "NaN"
  else begin
    if Float.sign_bit x then Buffer.add_char out '-';
    let a = abs_float x in
    if a = infinity then Buffer.add_string out "inf"
    else if a = 0. then Buffer.add_char out '0'
    else begin
      (* shortest %.pg that round-trips *)
      let s = ref "" in
      for p = 1 to 17 do
        if !s = "" then begin
          let t = Printf.sprintf "%.*g" p a in
          if float_of_string t = a then s := t
        end
      done;
      if !s = "" then s := Printf.sprintf "%.17g" a;
      (* expand exponent form to plain decimal *)
      match String.index_opt !s 'e' with
      | None -> Buffer.add_string out !s
      | Some ei ->
        let mant = String.sub !s 0 ei in
        let exp = int_of_string
            (String.sub !s (ei + 1) (String.length !s - ei - 1)) in
        let digits, frac =
          match String.index_opt mant '.' with
          | None -> (mant, 0)
          | Some di ->
            (String.sub mant 0 di
             ^ String.sub mant (di + 1) (String.length mant - di - 1),
             String.length mant - di - 1) in
        let point = String.length digits - frac + exp in
        if point <= 0 then begin
          Buffer.add_string out "0.";
          for _ = 1 to -point do Buffer.add_char out '0' done;
          Buffer.add_string out digits
        end else if point >= String.length digits then begin
          Buffer.add_string out digits;
          for _ = 1 to point - String.length digits do
            Buffer.add_char out '0'
          done
        end else begin
          Buffer.add_string out (String.sub digits 0 point);
          Buffer.add_char out '.';
          Buffer.add_string out
            (String.sub digits point (String.length digits - point))
        end
    end
  end

(* Fixed decimals, as {:.N} (ties to even via C printf). *)
let put_fixed x prec out =
  if not (Float.is_finite x) then put_f64 x out
  else Buffer.add_string out (Printf.sprintf "%.*f" prec x)

let bool_word b = if b then "true" else "false"

type fixed = float * int
type quoted = string * bool

let rec put_to piece out =
  match piece with
  | Str s -> Buffer.add_string out s
  | Word w -> Buffer.add_string out (word_on w (Bytes.make 16 '\000'))
  | Tight t -> Bytes.iter (fun c -> letter (Char.code c) out) t
  | Packed p -> Buffer.add_string out (packed_text p)
  | Real x | Float x -> put_f64 x out
  | Usize n -> put_u64 (Int64.of_int n) out
  | U32 n -> put_u64 (Int64.of_int32 n) out
  | U64 n -> put_u64 n out
  | I64 n -> put_i64 n out
  | I32 n -> put_i64 (Int64.of_int32 n) out
  | Bool b -> put_to (Str (bool_word b)) out
  | Char c -> Buffer.add_char out c
  | Fixed (x, prec) -> put_fixed x prec out
  | Quoted (s, ctl) -> put_quoted s ctl out
  | Sep ->
    let n = Buffer.length out in
    if n > 0 then begin
      let last = Buffer.nth out (n - 1) in
      if last <> '[' && last <> '{' then Buffer.add_char out ','
    end

and put_quoted s ctl out =
  Buffer.add_char out '"';
  let from = ref 0 in
  String.iteri (fun i c ->
    let esc = match c with
      | '"' -> "\\\""
      | '\\' -> "\\\\"
      | '\n' when ctl -> "\\n"
      | '\t' when ctl -> "\\t"
      | _ -> "" in
    if esc <> "" || c < ' ' then begin
      Buffer.add_substring out s !from (i - !from);
      Buffer.add_string out esc;
      if esc = "" then begin
        Buffer.add_string out (if Char.code c < 16 then "\\u000" else "\\u001");
        Buffer.add_char out "0123456789abcdef".[Char.code c land 15]
      end;
      from := i + 1
    end) s;
  Buffer.add_substring out s !from (String.length s - !from);
  Buffer.add_char out '"'

let cat pieces =
  let out = Buffer.create 64 in
  List.iter (fun p -> put_to p out) pieces;
  Buffer.contents out

let word_text w = cat [Word w]

(* ---- IO errors ---- *)

let errno_text = function
  | 1 -> "Operation not permitted"
  | 2 -> "No such file or directory"
  | 5 -> "Input/output error"
  | 12 -> "Cannot allocate memory"
  | 13 -> "Permission denied"
  | 16 -> "Device or resource busy"
  | 17 -> "File exists"
  | 20 -> "Not a directory"
  | 21 -> "Is a directory"
  | 22 -> "Invalid argument"
  | 24 -> "Too many open files"
  | 26 -> "Text file busy"
  | 27 -> "File too large"
  | 28 -> "No space left on device"
  | 30 -> "Read-only file system"
  | 32 -> "Broken pipe"
  | 36 -> "File name too long"
  | 40 -> "Too many levels of symbolic links"
  | 122 -> "Disk quota exceeded"
  | _ -> "System error"

type io_kind = Invalid_data | Invalid_input | Write_zero | Other_kind
type io_error = Os_error of int | Kind_error of io_kind

let message_text = function
  | Invalid_data -> "stream did not contain valid UTF-8"
  | Invalid_input -> "file name contained an unexpected NUL byte"
  | Write_zero -> "failed to write whole buffer"
  | Other_kind -> "input or output failed"

let put_io_error e out =
  match e with
  | Os_error code ->
    List.iter (fun p -> put_to p out)
      [Str (errno_text code); Str " (os error "; I32 (Int32.of_int code);
       Char ')']
  | Kind_error k -> put_to (Str (message_text k)) out

let io_error_text e =
  let out = Buffer.create 64 in put_io_error e out; Buffer.contents out

(* ---- parsing whole numbers ---- *)

let parse_usize s =
  let b = s in
  if b = "" then None
  else begin
    let i = ref 0 in
    if b.[0] = '+' then begin
      i := 1;
      if !i >= String.length b then i := -1
    end;
    if !i < 0 then None
    else begin
      let n = ref 0 and ok = ref true in
      while !ok && !i < String.length b do
        let c = b.[!i] in
        if c < '0' || c > '9' then ok := false
        else begin
          let d = Char.code c - Char.code '0' in
          if !n > (max_int - d) / 10 then ok := false
          else begin n := !n * 10 + d; incr i end
        end
      done;
      if !ok then Some !n else None
    end
  end

let parse_i64 s =
  let b = s in
  if b = "" then None
  else begin
    let neg, from =
      if b.[0] = '-' then (true, 1)
      else if b.[0] = '+' then (false, 1)
      else (false, 0) in
    if from >= String.length b then None
    else begin
      (* count down from zero when minus, so min_int fits *)
      let n = ref 0L and ok = ref true and i = ref from in
      while !ok && !i < String.length b do
        let c = b.[!i] in
        if c < '0' || c > '9' then ok := false
        else begin
          let d = Int64.of_int (Char.code c - Char.code '0') in
          let m = Int64.mul !n 10L in
          if !n <> 0L && Int64.div m 10L <> !n then ok := false
          else begin
            let m' = if neg then Int64.sub m d else Int64.add m d in
            if (neg && m' > m) || (not neg && m' < m) then ok := false
            else begin n := m'; incr i end
          end
        end
      done;
      if !ok then Some !n else None
    end
  end

(* ---- searching / splitting ---- *)

let is a b = a = b

let same a b =
  String.length a = String.length b
  && (a = "" || a.[String.length a - 1] = b.[String.length b - 1])
  && is a b

let stands p h i =
  i >= 0 && i + String.length p <= String.length h
  && String.sub h i (String.length p) = p

let find hay pat from =
  if pat = "" then (if from <= String.length hay then Some from else None)
  else begin
    let found = ref None and i = ref (max from 0) in
    while !found = None && !i < String.length hay do
      if stands pat hay !i then found := Some !i else incr i
    done;
    !found
  end

let has hay pat = find hay pat 0 <> None
let starts s p = stands p s 0
let ends s p =
  String.length s >= String.length p
  && stands p s (String.length s - String.length p)

(* Which of the space-split words of [list] [w] is, or max_int. *)
let which w list =
  if w = "" then max_int
  else begin
    let words = String.split_on_char ' ' list in
    let rec go i = function
      | [] -> max_int
      | x :: rest ->
        if x = w && not (String.contains w ' ') then i else go (i + 1) rest
    in
    (* upstream counts only non-empty word starts *)
    let rec go2 i = function
      | [] -> max_int
      | "" :: rest -> go2 i rest
      | x :: rest -> if x = w then i else go2 (i + 1) rest
    in
    ignore go; go2 0 words
  end

let among w list = which w list <> max_int

(* Next word of [s] from byte [!i], which then is the one after it. *)
let word s i =
  let gap j =
    j < String.length s
    && (let c = Char.code s.[j] in (c >= 9 && c <= 13) || c = 32) in
  while gap !i do incr i done;
  let from = !i in
  while !i < String.length s && not (gap !i) do incr i done;
  if from <= String.length s
  then String.sub s from (min !i (String.length s) - from) else ""

let nth s k =
  let i = ref 0 in
  for _ = 1 to k do ignore (word s i) done;
  word s i

let trim s = if nth s 1 = "" then nth s 0 else s

let after s c =
  let i = ref (String.length s) in
  while !i > 0 && s.[!i - 1] <> c do decr i done;
  String.sub s !i (String.length s - !i)

let lower s =
  String.map (fun c ->
    if c >= 'A' && c <= 'Z' then Char.chr (Char.code c + 32) else c) s
