(* conv.ml — 1:1 counterpart of upstream bob src/conv.rt (278 lines).
   Conversions that hold for every input: a count too large for f64
   rounds as hardware would; one too large for its target panics
   ("number out of range"), as try_from().unwrap() would in Rust.
   Strict integer arithmetic panics on overflow ("arithmetic
   overflow"), as Rust debug builds do. OCaml int is 63-bit on
   64-bit platforms, so usize/u64 surfaces ride on Int64. *)

let too_big () = failwith "number out of range"
let overflow () = failwith "arithmetic overflow"

(* ---- ToF64 ---- *)
let f64_of_int32 (n : int32) = Int32.to_float n
let f64_of_int (n : int) = float_of_int n

(* wide_f64: usize/u64. Small values convert directly; large ones
   split hi/lo 32-bit halves so rounding matches hardware. *)
let rec f64_of_int64 (n : int64) =
  let open Int64 in
  if n >= 0L && n <= 0xffff_ffffL then to_float n
  else if n >= 0L then
    let hi = shift_right_logical n 32 in
    let lo = logand n 0xffff_ffffL in
    to_float hi *. 4294967296. +. to_float lo
  else
    (* i64: magnitude first, then sign (unsigned_abs) *)
    let m = if n = min_int then 9223372036854775808. else f64_of_int64 (neg n) in
    -.m

let f64_in_int64 = f64_of_int64
let f64_in_int = f64_of_int
let f64_in_int32 = f64_of_int32

(* u128: hi/lo 64-bit halves *)
let f64_of_u128 hi lo =
  f64_of_int64 hi *. 18446744073709551616. +. f64_of_int64 lo

(* ---- ToU32 ---- *)
let u32_of_int n =
  if n < 0 || n > 0xffff_ffff then too_big ();
  Int32.of_int n

let u32_of_int64 n =
  if n < 0L || n > 0xffff_ffffL then too_big ();
  Int64.to_int32 n

let u32_of_int32 (n : int32) =
  if n < 0l then too_big ();
  n

let u32_in_int = u32_of_int
let u32_in_int64 = u32_of_int64
let u32_in_int32 = u32_of_int32

(* ---- ToI64 ---- *)
let i64_of_int n = Int64.of_int n
let i64_of_int32 n = Int64.of_int32 n
let i64_of_u64 n =
  if n < 0L then too_big ();
  n

(* ---- ToUsize (OCaml int) ---- *)
let usize_of_int64 n =
  if n < 0L || n > Int64.of_int max_int then too_big ();
  Int64.to_int n

let usize_of_int32 n =
  if n < 0l then too_big ();
  Int32.to_int n

let usize_of_int n =
  if n < 0 then too_big ();
  n

(* ---- Strict: checked arithmetic, panic on overflow ---- *)
module Strict_int = struct
  type t = int
  let plus a b =
    let r = a + b in
    if (b > 0 && r < a) || (b < 0 && r > a) then overflow ();
    r
  let minus a b =
    let r = a - b in
    if (b < 0 && r < a) || (b > 0 && r > a) then overflow ();
    r
  let times a b =
    if a <> 0 && (a * b) / a <> b then overflow ();
    a * b
  let modulo a b =
    if b = 0 then overflow ();
    a mod b
  let over a b =
    if b = 0 || (a = min_int && b = -1) then overflow ();
    a / b
  let up a = plus a 1
  let lsh a n =
    if n < 0 || n >= Sys.int_size then overflow ();
    a lsl n
  let rsh a n =
    if n < 0 || n >= Sys.int_size then overflow ();
    a asr n
end

module Strict_int64 = struct
  type t = int64
  let plus a b =
    let r = Int64.add a b in
    if (b > 0L && r < a) || (b < 0L && r > a) then overflow ();
    r
  let minus a b =
    let r = Int64.sub a b in
    if (b < 0L && r < a) || (b > 0L && r > a) then overflow ();
    r
  let times a b =
    if a <> 0L && Int64.div (Int64.mul a b) a <> b then overflow ();
    Int64.mul a b
  let modulo a b =
    if b = 0L then overflow ();
    Int64.rem a b
  let over a b =
    if b = 0L || (a = Int64.min_int && b = -1L) then overflow ();
    Int64.div a b
  let up a = plus a 1L
  let lsh a n =
    if n < 0 || n >= 64 then overflow ();
    Int64.shift_left a n
  let rsh a n =
    if n < 0 || n >= 64 then overflow ();
    Int64.shift_right a n
  let rsh_logical a n =
    if n < 0 || n >= 64 then overflow ();
    Int64.shift_right_logical a n
end

module Strict_int32 = struct
  type t = int32
  let plus a b =
    let r = Int64.add (Int64.of_int32 a) (Int64.of_int32 b) in
    if r > 2147483647L || r < -2147483648L then overflow ();
    Int64.to_int32 r
  let minus a b =
    let r = Int64.sub (Int64.of_int32 a) (Int64.of_int32 b) in
    if r > 2147483647L || r < -2147483648L then overflow ();
    Int64.to_int32 r
  let times a b =
    let r = Int64.mul (Int64.of_int32 a) (Int64.of_int32 b) in
    if r > 2147483647L || r < -2147483648L then overflow ();
    Int64.to_int32 r
  let modulo a b =
    if b = 0l then overflow ();
    Int32.rem a b
  let over a b =
    if b = 0l || (a = Int32.min_int && b = -1l) then overflow ();
    Int32.div a b
  let up a = plus a 1l
  let lsh a n =
    if n < 0 || n >= 32 then overflow ();
    Int32.shift_left a n
  let rsh a n =
    if n < 0 || n >= 32 then overflow ();
    Int32.shift_right a n
end

(* u8 strict: values held in int, range-checked *)
module Strict_u8 = struct
  type t = int
  let chk r = if r < 0 || r > 255 then overflow (); r
  let plus a b = chk (a + b)
  let minus a b = chk (a - b)
  let times a b = chk (a * b)
  let modulo a b = if b = 0 then overflow (); a mod b
  let over a b = if b = 0 then overflow (); a / b
  let up a = chk (a + 1)
  let lsh a n = if n < 0 || n >= 8 then overflow (); chk (a lsl n)
  let rsh a n = if n < 0 || n >= 8 then overflow (); a lsr n
end
