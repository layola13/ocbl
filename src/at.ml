(* at.ml — counterpart of upstream bob src/at.rt (201 lines).
   Checked indexing: where the bound comes from the data itself
   (a face's vertex index, a node id read from a tree), [at] is
   the index, and an index past the end panics "index out of
   range", as in Rust. [span] is the checked range slice, on
   arrays and on text (splitting a UTF-8 character panics too).
   [Cold] is the same checked indexing out of line, for code
   outside the hot loops; [Cold.far]/[far_mut] are its names of
   their own for the cold places of a file whose others are hot. *)

let out_of_range () = failwith "index out of range"

let at a i =
  if i < 0 || i >= Array.length a then out_of_range () else a.(i)

let at_mut a i v =
  if i < 0 || i >= Array.length a then out_of_range () else a.(i) <- v

let at_list l i =
  if i < 0 then out_of_range ()
  else match List.nth_opt l i with
    | Some x -> x
    | None -> out_of_range ()

let span a lo hi =
  if lo < 0 || hi < lo || hi > Array.length a then out_of_range ()
  else Array.sub a lo (hi - lo)

let span_mut a lo hi f =
  if lo < 0 || hi < lo || hi > Array.length a then out_of_range ()
  else for i = lo to hi - 1 do a.(i) <- f a.(i) done

(* UTF-8 boundary: not a continuation byte (10xxxxxx) *)
let is_boundary s i =
  i = 0 || i = String.length s
  || Char.code s.[i] land 0xC0 <> 0x80

let str_span s lo hi =
  if lo < 0 || hi < lo || hi > String.length s
     || not (is_boundary s lo) || not (is_boundary s hi)
  then out_of_range ()
  else String.sub s lo (hi - lo)

module Cold = struct
  let at a i = at a i
  let at_mut a i v = at_mut a i v
  let far a i = at a i
  let far_mut a i v = at_mut a i v
  let span a lo hi = span a lo hi
  let str_span s lo hi = str_span s lo hi
end
