(* num.ml — 1:1 counterpart of upstream bob src/num.rt (488 lines).
   Numbers to and from decimal text, by whole-number arithmetic:
   the standard library's tables of powers of ten and the code
   around them would be 20 KB of the binary.
   Copied: Big (32 bits a place), sign, parts, shortest (both the
   u128 path and the Big path), put_digits, put_f64, put_fixed,
   nearest, scaled, parse_f64, exact, byte.  OCaml has no u128, so
   the few u128 spots run on a (hi, lo) pair of int64 below; every
   other step is upstream's, wrapping arithmetic included.
   put_* append to a Buffer where upstream appends to a String. *)

(* ---- u128 as (hi, lo), unsigned ---- *)
type u128 = int64 * int64

let u128_of_u64 (x : int64) : u128 = (0L, x)
let u128_is_zero ((h, l) : u128) = h = 0L && l = 0L

let u128_cmp ((h1, l1) : u128) ((h2, l2) : u128) : int =
  let c = Int64.unsigned_compare h1 h2 in
  if c <> 0 then c else Int64.unsigned_compare l1 l2

let u128_shl ((h, l) : u128) (s : int) : u128 =
  if s >= 128 then (0L, 0L)
  else if s >= 64 then (Int64.shift_left l (s - 64), 0L)
  else if s = 0 then (h, l)
  else
    ( Int64.logor (Int64.shift_left h s)
        (Int64.shift_right_logical l (64 - s)),
      Int64.shift_left l s )

let u128_shr ((h, l) : u128) (s : int) : u128 =
  if s >= 128 then (0L, 0L)
  else if s >= 64 then (0L, Int64.shift_right_logical h (s - 64))
  else if s = 0 then (h, l)
  else
    ( Int64.shift_right_logical h s,
      Int64.logor (Int64.shift_right_logical l s)
        (Int64.shift_left h (64 - s)) )

let u128_land ((h1, l1) : u128) ((h2, l2) : u128) : u128 =
  (Int64.logand h1 h2, Int64.logand l1 l2)

let u128_add ((h1, l1) : u128) ((h2, l2) : u128) : u128 =
  let l = Int64.add l1 l2 in
  let carry = if Int64.unsigned_compare l l1 < 0 then 1L else 0L in
  (Int64.add (Int64.add h1 h2) carry, l)

let u128_sub ((h1, l1) : u128) ((h2, l2) : u128) : u128 =
  let l = Int64.sub l1 l2 in
  let borrow = if Int64.unsigned_compare l1 l2 < 0 then 1L else 0L in
  (Int64.sub (Int64.sub h1 h2) borrow, l)

let u128_mul10 (x : u128) : u128 =
  u128_add (u128_shl x 3) (u128_shl x 1)

(* u64 * u64 -> u128, by 32-bit halves. *)
let u128_mul_u64 (a : int64) (b : int64) : u128 =
  let mask = 0xffff_ffffL in
  let a0 = Int64.logand a mask and a1 = Int64.shift_right_logical a 32 in
  let b0 = Int64.logand b mask and b1 = Int64.shift_right_logical b 32 in
  let p00 = Int64.mul a0 b0 in
  let p01 = Int64.mul a0 b1 in
  let p10 = Int64.mul a1 b0 in
  let p11 = Int64.mul a1 b1 in
  let mid =
    Int64.add (Int64.shift_right_logical p00 32)
      (Int64.add (Int64.logand p01 mask) (Int64.logand p10 mask))
  in
  let lo =
    Int64.logor (Int64.shift_left mid 32) (Int64.logand p00 mask)
  in
  let hi =
    Int64.add p11
      (Int64.add (Int64.shift_right_logical p01 32)
         (Int64.add (Int64.shift_right_logical p10 32)
            (Int64.shift_right_logical mid 32)))
  in
  (hi, lo)

(* u128 / u64 and the remainder, by long division. *)
let u128_divmod_u64 (x : u128) (d : int64) : u128 * int64 =
  let dd = u128_of_u64 d in
  let q = ref (0L, 0L) and r = ref (0L, 0L) in
  for i = 127 downto 0 do
    let bit =
      Int64.logand (snd (u128_shr x i)) 1L
    in
    r := u128_add (u128_shl !r 1) (0L, bit);
    if u128_cmp !r dd >= 0 then begin
      r := u128_sub !r dd;
      q := u128_add !q (u128_shl (0L, 1L) i)
    end
  done;
  (!q, snd !r)

let leading_zeros64 (x : int64) : int =
  let n = ref 0 and v = ref x in
  if !v = 0L then 64
  else begin
    while Int64.logand !v (Int64.shift_left 1L 63) = 0L do
      v := Int64.shift_left !v 1;
      incr n
    done;
    !n
  end

(* ---- Big: a whole number of any size, 32 bits a place, the
   lowest first, no zeros on top.  Limbs are int64 holding u32. ---- *)
type big = { mutable limbs : int64 array }

let big_empty () : big = { limbs = [||] }

(* Makes it self * k + c, for k up to 2^32 and c below that. *)
let big_scale (b : big) (k : int64) (c0 : int64) : unit =
  let c = ref c0 in
  for i = 0 to Array.length b.limbs - 1 do
    let v = Int64.add (Int64.mul b.limbs.(i) k) !c in
    b.limbs.(i) <- Int64.logand v 0xffff_ffffL;
    c := Int64.shift_right_logical v 32
  done;
  if !c > 0L then
    b.limbs <- Array.append b.limbs [| Int64.logand !c 0xffff_ffffL |]

(* n * k^times *)
let big_new (n : int64) (k : int64) (times : int) : big =
  let b = big_empty () in
  big_scale b 1L (Int64.shift_right_logical n 32);
  big_scale b (Int64.shift_left 1L 32) (Int64.logand n 0xffff_ffffL);
  let i = ref 0 in
  while !i < times do
    big_scale b k 0L;
    incr i
  done;
  b

let big_bits (b : big) : int =
  let n = Array.length b.limbs in
  if n = 0 then 0
  else (n land 0xffff) * 32 - (leading_zeros64 b.limbs.(n - 1) - 32)

let big_limb (b : big) (i : int) : int64 =
  if i < Array.length b.limbs then b.limbs.(i) else 0L

(* The sign of a - b, or of 2a - b. *)
let sign (a : big) (b : big) (twice : bool) : int64 =
  let i = ref (max (Array.length a.limbs) (Array.length b.limbs)) in
  let d = ref 0L in
  let out = ref None in
  while !i > 0 && !out = None do
    decr i;
    let x = big_limb a !i in
    d :=
      Int64.sub
        (Int64.add
           (Int64.add (Int64.shift_left !d 32) x)
           (if twice then x else 0L))
        (big_limb b !i);
    (* The places below add less than 2 and take off less than 1. *)
    if !d > 0L then out := Some 1L
    else if !d < -1L then out := Some (-1L)
  done;
  match !out with Some v -> v | None -> !d

(* Takes b off, and says whether that fits.  If it doesn't, nothing
   changes. *)
let big_take (a : big) (b : big) : bool =
  if sign a b false < 0L then false
  else begin
    let low = ref 0L in
    for i = 0 to Array.length a.limbs - 1 do
      let v = Int64.add (Int64.sub (big_limb a i) (big_limb b i)) !low in
      a.limbs.(i) <- Int64.logand v 0xffff_ffffL;
      low := Int64.shift_right v 63
    done;
    let n = ref (Array.length a.limbs) in
    while !n > 0 && a.limbs.(!n - 1) = 0L do
      decr n
    done;
    if !n < Array.length a.limbs then
      a.limbs <- Array.sub a.limbs 0 !n;
    true
  end

(* m and e of a finite x = m * 2^e that isn't below 0. *)
let parts (x : float) : int64 * int =
  let b = Int64.bits_of_float x in
  let m = Int64.logand b 0xf_ffff_ffff_ffffL in
  let e =
    Int64.to_int
      (Int64.logand (Int64.shift_right_logical b 52) 0x7ffL)
  in
  if e = 0 then (m, -1074)
  else (Int64.logor m 0x10_0000_0000_0000L, e - 1075)

(* The shortest digits that read back as x > 0, and of those the
   closest to it: (d, p) for d * 10^p. *)
let shortest (x : float) : int64 * int =
  let (m, e) = parts x in
  let even = Int64.logand m 1L = 0L in
  (* In quarters of 2^e: half the way to the next number up is 2,
     and down it may be 1. *)
  let below = if m = 0x10_0000_0000_0000L then 1L else 2L in
  let p = ref 0 and d = ref 0L in
  if e <= 0 && e > -122 then begin
    (* The whole part, then the digits of the fraction r / 2^s. *)
    let s = (2 - e) land 127 in
    let one = u128_shl (0L, 1L) s in
    let r = ref (u128_of_u64 (Int64.shift_left m 2)) in
    (* What a quarter of 2^e has become. *)
    let t = ref (0L, 1L) in
    let out = ref None in
    while !out = None do
      d :=
        Int64.add (Int64.mul !d 10L)
          (Int64.logand (snd (u128_shr !r s)) 0xffff_ffff_ffff_ffffL);
      r := u128_land !r (u128_sub one (0L, 1L));
      let hi = u128_shl !t 1 in
      let lo = if below = 1L then !t else hi in
      let up = u128_add !r hi in
      let low =
        u128_cmp !r lo < 0 || (even && u128_cmp !r lo = 0)
      in
      let high =
        u128_cmp up one > 0 || (even && u128_cmp up one = 0)
      in
      if low || high then begin
        let near = u128_cmp (u128_add !r !r) one >= 0 in
        out :=
          Some
            ( (if high && (near || not low) then Int64.add !d 1L
               else !d),
              !p )
      end
      else begin
        r := u128_mul10 !r;
        t := u128_mul10 !t;
        p := !p - 1
      end
    done;
    match !out with Some v -> v | None -> assert false
  end
  else begin
    (* The same with whole numbers of any size, from the first digit
       of a number over 1. *)
    let r = big_new (Int64.shift_left m 2) 2L e in
    let one = big_new 4L 2L (-e) in
    let lo = big_new below 2L e in
    let hi = big_new 2L 2L e in
    while sign r one false >= 0L do
      big_scale one 10L 0L;
      p := !p + 1
    done;
    let out = ref None in
    while !out = None do
      let l = sign r lo false in
      (* r + hi - one: hi is lo, or twice that. *)
      let rest = { limbs = Array.copy one.limbs } in
      ignore (big_take rest r);
      let h = sign hi rest false in
      let low = l < 0L || (even && l = 0L) in
      let high = h > 0L || (even && h = 0L) in
      if low || high then begin
        let near = sign r one true >= 0L in
        out :=
          Some
            ( (if high && (near || not low) then Int64.add !d 1L
               else !d),
              !p )
      end
      else begin
        big_scale r 10L 0L;
        big_scale lo 10L 0L;
        big_scale hi 10L 0L;
        d := Int64.mul !d 10L;
        while big_take r one do
          d := Int64.add !d 1L
        done;
        p := !p - 1
      end
    done;
    match !out with Some v -> v | None -> assert false
  end

(* Writes n, with zeros in front up to width places. *)
let put_digits (n : int64) (width : int) (out : Buffer.t) : unit =
  let buf = Bytes.make 20 '0' in
  let v = ref n and i = ref 20 in
  while (!v <> 0L || (20 - !i < width && !i > 0)) && !i > 0 do
    decr i;
    Bytes.set buf !i
      (Char.chr
         (Char.code '0'
          + Int64.to_int (Int64.unsigned_rem !v 10L)));
    v := Int64.unsigned_div !v 10L
  done;
  Buffer.add_subbytes out buf !i (20 - !i)

(* x as {} writes it: shortest round-trip digits, inf / -inf / NaN. *)
let put_f64 (x : float) (out : Buffer.t) : unit =
  let bits = Int64.bits_of_float x in
  let a = Int64.logand bits 0x7fff_ffff_ffff_ffffL in
  if Int64.unsigned_compare a 0x7ff0_0000_0000_0000L > 0 then
    Buffer.add_string out "NaN"
  else begin
    if bits <> a then Buffer.add_char out '-';
    if a = 0x7ff0_0000_0000_0000L then Buffer.add_string out "inf"
    else if a = 0L then Buffer.add_char out '0'
    else begin
      (* A whole number up to 2^31 is its own digits. *)
      let ax = Float.abs x in
      let (d, p) =
        if ax < 2147483648. && Float.trunc ax = ax then
          (Int64.of_float ax, 0)
        else shortest (Int64.float_of_bits a)
      in
      if p >= 0 then begin
        put_digits d 1 out;
        for _ = 1 to p do
          Buffer.add_char out '0'
        done
      end
      else begin
        (* The places after the point, of which the last 19 at most
           have digits. *)
        let n = -p in
        let cut = ref 1L and i = ref 0 in
        while !i < n && !i < 19 do
          cut := Int64.mul !cut 10L;
          incr i
        done;
        put_digits (Int64.unsigned_div d !cut) 1 out;
        Buffer.add_char out '.';
        while !i < n do
          Buffer.add_char out '0';
          incr i
        done;
        put_digits (Int64.unsigned_rem d !cut) (min n 19) out
      end
    end
  end

(* x with prec digits after the point, up to 19, as {:.prec} writes
   it (ties to even). *)
let put_fixed (x : float) (prec : int) (out : Buffer.t) : unit =
  if not (Float.is_finite x) then put_f64 x out
  else begin
    if Float.sign_bit x then Buffer.add_char out '-';
    let (m, e) = parts (Float.abs x) in
    if e > 0 then begin
      (* A whole number of more than 53 bits: its digits, from the
         last. *)
      let n = big_new m 2L e in
      let digits = ref [] in
      while Array.length n.limbs > 0 do
        let left = ref 0L in
        for i = Array.length n.limbs - 1 downto 0 do
          let v =
            Int64.logor (Int64.shift_left !left 32) n.limbs.(i)
          in
          n.limbs.(i) <-
            Int64.logand (Int64.unsigned_div v 10L) 0xffff_ffffL;
          left := Int64.unsigned_rem v 10L
        done;
        let len = ref (Array.length n.limbs) in
        while !len > 0 && n.limbs.(!len - 1) = 0L do
          decr len
        done;
        if !len < Array.length n.limbs then
          n.limbs <- Array.sub n.limbs 0 !len;
        digits :=
          Char.chr (Char.code '0' + Int64.to_int (Int64.logand !left 15L))
          :: !digits
      done;
      List.iter (Buffer.add_char out) !digits
    end;
    let whole = ref 0L and part = ref 0L in
    if e <= 0 && e > -128 then begin
      let s = -e in
      let one = u128_shl (0L, 1L) s in
      whole :=
        if s >= 64 then 0L
        else
          Int64.logand (Int64.shift_right_logical m s)
            0xffff_ffff_ffff_ffffL;
      let r = ref (u128_land (u128_of_u64 m) (u128_sub one (0L, 1L))) in
      let top = ref 1L in
      for _ = 1 to prec do
        r := u128_mul10 !r;
        part :=
          Int64.add (Int64.mul !part 10L)
            (Int64.logand (snd (u128_shr !r s)) 15L);
        r := u128_land !r (u128_sub one (0L, 1L));
        top := Int64.mul !top 10L
      done;
      let twice = u128_add !r !r in
      let last = if prec = 0 then !whole else !part in
      if
        u128_cmp twice one > 0
        || (u128_cmp twice one = 0 && Int64.logand last 1L = 1L)
      then begin
        part := Int64.add !part 1L;
        if !part = !top then begin
          part := 0L;
          whole := Int64.add !whole 1L
        end
      end
    end;
    if e <= 0 then put_digits !whole 1 out;
    if prec > 0 then begin
      Buffer.add_char out '.';
      put_digits !part prec out
    end
  end

(* q * 2^e to the nearest number, the even one if there are two;
   more says it is a little more than that, for a q from 2^55 up. *)
let nearest (q0 : u128) (more0 : bool) (e0 : int) : float =
  let q = ref q0 and e = ref e0 and more = ref more0 in
  while u128_is_zero (u128_shr !q 54) && not (u128_is_zero !q) do
    q := u128_shl !q 1;
    e := !e - 1
  done;
  (* Two bits more than a number holds.  One near 0 holds fewer. *)
  while
    (not (u128_is_zero (u128_shr !q 55)))
    || (!e < -1076 && not (u128_is_zero !q))
  do
    more := !more || Int64.logand (snd !q) 1L = 1L;
    q := u128_shr !q 1;
    e := !e + 1
  done;
  let m = ref (snd (u128_shr !q 2)) in
  let tail = Int64.logand (snd !q) 3L in
  if tail > 2L || (tail = 2L && (!more || Int64.logand !m 1L = 1L))
  then m := Int64.add !m 1L;
  if Int64.shift_right_logical !m 53 = 1L then begin
    m := Int64.shift_right_logical !m 1;
    e := !e + 1
  end;
  if Int64.shift_right_logical !m 52 = 0L then
    Int64.float_of_bits !m
  else begin
    let up = !e + 1076 in
    if up >= 2046 then Float.infinity
    else
      Int64.float_of_bits
        (Int64.add
           (Int64.shift_left (Int64.of_int (up land 0x7ff)) 52)
           !m)
  end

(* The nearest number to d * 10^e for at most 19 digits and a
   small e. *)
let scaled (d : int64) (e : int) : float =
  let n = abs e in
  if
    Int64.unsigned_compare d 0x20_0000_0000_0000L <= 0 && n <= 22
  then begin
    (* Both are exact, so the one operation rounds right. *)
    let p = ref 1.0 in
    for _ = 1 to n do
      p := !p *. 10.0
    done;
    if e < 0 then Int64.to_float d /. !p
    else Int64.to_float d *. !p
  end
  else begin
    let p = ref 1L in
    for _ = 1 to n do
      p := Int64.mul !p 5L
    done;
    if e >= 0 then nearest (u128_mul_u64 d !p) false e
    else begin
      let s = leading_zeros64 d + 63 in
      let q = u128_shl (u128_of_u64 d) s in
      let (quo, rem) = u128_divmod_u64 q !p in
      nearest quo (rem <> 0L) (e - s)
    end
  end

let byte (b : string) (i : int) : int =
  if i < String.length b then Char.code b.[i] else 0

(* The nearest number to any digits times 10^e. *)
let exact (digits : int64 array) (e : int) : float =
  let a = big_empty () in
  Array.iter (fun v -> big_scale a 10L v) digits;
  let i = ref 0 in
  while !i < e do
    big_scale a 10L 0L;
    incr i
  done;
  let b = big_new 1L 10L (-e) in
  (* a / b between 1/2 and 2, then its first 64 bits. *)
  let k = big_bits b - big_bits a in
  let i = ref 0 in
  while !i < k do
    big_scale a 2L 0L;
    incr i
  done;
  let i = ref 0 in
  while !i > k do
    big_scale b 2L 0L;
    decr i
  done;
  let q = ref 0L in
  for _ = 1 to 64 do
    q :=
      Int64.logor (Int64.shift_left !q 1)
        (if big_take a b then 1L else 0L);
    big_scale a 2L 0L
  done;
  nearest (u128_of_u64 !q) (Array.length a.limbs > 0) (-63 - k)

(* Decimal text to the nearest number, as parse::<f64> reads it. *)
let parse_f64 (s : string) : float option =
  let c0 = byte s 0 in
  let i = ref (if c0 = Char.code '-' || c0 = Char.code '+' then 1 else 0) in
  (* The digits from the first that isn't 0, also as a number while
     they fit, and the power of ten that they are to be multiplied
     by. *)
  let digits = ref (Array.make 16 0L) and ndigits = ref 0 in
  let push_digit v =
    if !ndigits = Array.length !digits then begin
      let bigger = Array.make (2 * Array.length !digits) 0L in
      Array.blit !digits 0 bigger 0 !ndigits;
      digits := bigger
    end;
    !digits.(!ndigits) <- v;
    incr ndigits
  in
  let d = ref 0L and e = ref 0 and any = ref false and dot = ref false in
  let stop = ref false in
  while not !stop do
    let c = byte s !i in
    if c = Char.code '.' && not !dot then dot := true
    else if c >= Char.code '0' && c <= Char.code '9' then begin
      any := true;
      let v = Int64.of_int (c - Char.code '0') in
      if !ndigits < 800 then begin
        if v > 0L || !ndigits > 0 then begin
          push_digit v;
          d := Int64.add (Int64.mul !d 10L) v
        end;
        e := !e - (if !dot then 1 else 0)
      end
      else begin
        (* Too far down to matter, but for not being 0. *)
        if v > 0L then !digits.(799) <- 1L;
        e := !e + (if !dot then 0 else 1)
      end
    end
    else stop := true;
    if not !stop then incr i
  done;
  let result =
    if !any then begin
      let bad = ref false in
      if byte s !i lor 32 = Char.code 'e' then begin
        incr i;
        let c = byte s !i in
        if c = Char.code '-' || c = Char.code '+' then incr i;
        let from = !i and n = ref 0 in
        while
          byte s !i >= Char.code '0' && byte s !i <= Char.code '9'
        do
          if !n < 100_000_000 then
            n := !n * 10 + (byte s !i land 15);
          incr i
        done;
        if !i = from then bad := true
        else e := if c = Char.code '-' then !e - !n else !e + !n
      end;
      if !bad || !i <> String.length s then None
      else begin
        let n = !ndigits in
        let size = !e + (n land 1023) in
        let x =
          if n > 0 && size > 310 then Float.infinity
          else if n > 0 && size > -330 then
            if n <= 19 && !e >= -27 && !e <= 27 then scaled !d !e
            else exact (Array.sub !digits 0 n) !e
          else 0.0
        in
        Some x
      end
    end
    else begin
      let rest =
        if !i < String.length s then
          String.sub s !i (String.length s - !i)
        else ""
      in
      let w = String.lowercase_ascii rest in
      if w = "nan" then Some Float.nan
      else if w = "inf" || w = "infinity" then Some Float.infinity
      else None
    end
  in
  match result with
  | None -> None
  | Some x -> Some (if c0 = Char.code '-' then -.x else x)

(* Convenience spellings for the wiring stage. *)
let f64_to_string (x : float) : string =
  let out = Buffer.create 24 in
  put_f64 x out;
  Buffer.contents out

let fixed_to_string (x : float) (prec : int) : string =
  let out = Buffer.create 24 in
  put_fixed x prec out;
  Buffer.contents out
