(* main.ml -- counterpart of upstream bob src/main.rt (100 lines).
   Upstream main.rt is only: the cat!/words!/put!/w!/t!/m! macros,
   the module list, and main() calling cli::run(). The macros
   become functions here; the entry point delegates to the CLI
   runner registered by the wiring layer (bob_cli), failing
   loudly if none is registered. *)

(* A piece of text for cat/put: strings, numbers, chars. *)
type piece =
  | PStr of string
  | PNum of float
  | PInt of int
  | PChar of char
  | PWord of word
  | PTight of string
  | PPacked of int
and word = { wlo : int64; whi : int64; wlen : int }

let put_to buf = function
  | PStr s | PTight s -> Buffer.add_string buf s
  | PNum v -> Buffer.add_string buf (Lang.fmt_num v)
  | PInt i -> Buffer.add_string buf (string_of_int i)
  | PChar c -> Buffer.add_char buf c
  | PWord w ->
    for i = 0 to w.wlen - 1 do
      let bits = if i < 8 then w.wlo else w.whi in
      let shift = (i mod 8) * 8 in
      Buffer.add_char buf
        (Char.chr (Int64.to_int
                     (Int64.logand (Int64.shift_right_logical
                                       bits shift) 0xffL)))
    done
  | PPacked _ ->
    (* Packed messages live in packed.ml; unresolved here. *)
    Lang.fail "packed message not resolved"

(* cat!: concatenate pieces into a string. *)
let cat pieces =
  let buf = Buffer.create 64 in
  List.iter (put_to buf) pieces;
  Buffer.contents buf

(* words!: the same as cat, for an error or a note. *)
let words pieces = cat pieces

(* put!: append pieces to a buffer, no string in between. *)
let put buf pieces = List.iter (put_to buf) pieces

(* w!: a text of up to 16 bytes as a word, packed into two
   64-bit halves (upstream u128). *)
let pack s =
  let n = String.length s in
  if n > 16 then Lang.fail ("word too long: " ^ s);
  let lo = ref 0L and hi = ref 0L in
  for i = 0 to n - 1 do
    let b = Int64.of_int (Char.code s.[i]) in
    if i < 8 then
      lo := Int64.logor !lo (Int64.shift_left b (i * 8))
    else
      hi := Int64.logor !hi (Int64.shift_left b ((i - 8) * 8))
  done;
  { wlo = !lo; whi = !hi; wlen = n }

let w s = PWord (pack s)
let word_text wd = cat [PWord wd]
let word_is wd s = word_text wd = s

(* t!: a longer text, kept tight; text() is the string. *)
let t s = PTight s
let tight_text = function PTight s -> s | p -> cat [p]

(* m!: a packed message, by index into packed.ml's table. *)
let m i = PPacked i

(* The module list, in upstream order. Only cli does IO; the
   rest is confined. *)
let modules =
  ["anim"; "at"; "blend"; "conv"; "cli"; "csg"; "decimate";
   "export"; "flat"; "files"; "inset"; "lang"; "math"; "gauge";
   "mend"; "mesh"; "num"; "packed"; "read"; "ops"; "real";
   "render"; "rig"; "text"; "unwrap"; "uv"]

let targets = "x86_64-linux"

(* main(): cli::run(). The runner is registered by the wiring
   layer so this module stays confined. *)
let cli_runner : (unit -> unit) option ref = ref None
let register_cli f = cli_runner := Some f

let main () =
  match !cli_runner with
  | Some run -> run ()
  | None -> Lang.fail "cli runner not registered"
