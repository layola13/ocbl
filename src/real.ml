(* real.ml — 1:1 counterpart of upstream bob src/real.rt (244 lines).
   Real numbers as Bob computes them: an f64 whose arithmetic leaves
   no proof goal.  In OCaml a float already carries NaN along as
   IEEE 754 says, so Real is a float and the operators are the plain
   ones; the checks that matter (a closed mesh, a finite pixel) look
   at the results.  Copied: rl, + - * / %, neg, ZERO/ONE, get,
   of_int/of_usize, saturating to_i64/to_usize (and _in forms),
   to_f32, is_nan/is_finite, abs/sqrt/floor/ceil/round/trunc/signum,
   sin/cos/tan/asin/acos/atan/atan2/exp/ln/powf/pow5/powi, min/max
   (upstream's, NaN-propagating the way theirs does), rem_euclid.
   Display is Num.put_f64's job upstream of the fmt impl; here
   [to_string] is the plain float spelling. *)

type t = float

let rl (x : float) : t = x
let zero : t = 0.0
let one : t = 1.0

let add (a : t) (b : t) : t = a +. b
let sub (a : t) (b : t) : t = a -. b
let mul (a : t) (b : t) : t = a *. b
let div (a : t) (b : t) : t = a /. b
(* Rust % on floats: truncated remainder, sign of the dividend. *)
let rem (a : t) (b : t) : t = mod_float a b
let neg (a : t) : t = -.a

let get (a : t) : float = a
let of_int (n : int64) : t = Int64.to_float n
let of_usize (n : int) : t = float_of_int n

(* Rounds toward zero and saturates at +-2^62 (upstream clamps to
   4.6e18 first), so a lattice cell plus a small offset can't
   overflow however far out the point is; a NaN gives 0. *)
let to_i64_in (a : t) : int64 =
  if Float.is_nan a then 0L
  else
    let x = if a > 4.6e18 then 4.6e18
            else if a < -4.6e18 then -4.6e18 else a in
    Int64.of_float x

let to_i64 (a : t) : int64 = to_i64_in a

(* Rounds toward zero and saturates at 0 and usize::MAX (OCaml int
   here); a NaN gives 0. *)
let to_usize_in (a : t) : int =
  if Float.is_nan a || a <= 0. then 0
  else if a >= float_of_int max_int then max_int
  else int_of_float a

let to_usize (a : t) : int = to_usize_in a

let to_f32 (a : t) : float =
  let arr = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 1 in
  arr.{0} <- a;
  arr.{0}

let is_nan (a : t) : bool = Float.is_nan a
let is_finite (a : t) : bool = Float.is_finite a
let abs (a : t) : t = Float.abs a
let sqrt (a : t) : t = Float.sqrt a
let floor (a : t) : t = Float.floor a
let ceil (a : t) : t = Float.ceil a
(* Rust round: half away from zero (Float.round does the same). *)
let round (a : t) : t = Float.round a
let trunc (a : t) : t = Float.trunc a
(* Rust signum: 1 / -1 / NaN, keeping the sign of zero. *)
let signum (a : t) : t =
  if Float.is_nan a then a
  else if a > 0. || (a = 0. && not (Float.sign_bit a)) then 1.
  else -1.

let sin (a : t) : t = Float.sin a
let cos (a : t) : t = Float.cos a
let tan (a : t) : t = Float.tan a
let asin (a : t) : t = Float.asin a
let acos (a : t) : t = Float.acos a
let atan (a : t) : t = Float.atan a
let atan2 (a : t) (x : t) : t = Float.atan2 a x
let exp (a : t) : t = Float.exp a
let ln (a : t) : t = Float.log a
let powf (a : t) (e : t) : t = a ** e
(* x^5 as powi(5) works it out: x (x^2)^2. *)
let pow5 (a : t) : t =
  let s = a *. a in
  a *. (s *. s)
let powi (a : t) (e : int) : t = a ** float_of_int e

(* Upstream min/max, not f64::min: a NaN on the left stays, a NaN on
   the right is dropped (o < self is false for NaN o). *)
let min (a : t) (o : t) : t = if o < a then o else a
let max (a : t) (o : t) : t = if o > a then o else a

let rem_euclid (a : t) (m : t) : t =
  let q = rem a m in
  if q < zero then q +. m else q

let to_string (a : t) : string = string_of_float a
