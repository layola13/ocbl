(* morph_test.ml -- Morph engine checks: parse, stacking,
   clamp/spec, registry, C vs OCaml bit-exact differential,
   loud errors, speed on a MakeHuman-sized synthetic plan.
   Build: ocamlopt -O3 -I src -ccopt -O3 -ccopt -ffp-contract=off
     -o morph_test unix.cmxa src/math.ml src/morph.ml
     src/morph_kernel.c tests/morph_test.ml -cclib -lpthread *)
open Morph

let failures = ref 0
let check name cond =
  if cond then Printf.printf "ok   %s\n" name
  else (incr failures; Printf.printf "FAIL %s\n" name)

let expect_error name f =
  check name (try f (); false with Morph_error _ -> true)

let () =
  (* parse: comments, blanks, unsorted input *)
  let t = parse_target_string ~name:"t"
      "# comment\n2 0 0 1\n\n0 1 0 0 # tail\n" in
  check "parse entries" (target_entries t = 2 && t.idx = [| 0; 2 |]);
  check "parse delta order"
    (t.delta = [| 1.; 0.; 0.; 0.; 0.; 1. |]);
  expect_error "duplicate index rejected" (fun () ->
    ignore (parse_target_string "1 0 0 0\n1 1 0 0\n"));
  expect_error "bad field count rejected" (fun () ->
    ignore (parse_target_string "1 0 0\n"));
  expect_error "negative index rejected" (fun () ->
    ignore (parse_target_string "-1 0 0 0\n"));
  expect_error "nan offset rejected" (fun () ->
    ignore (parse_target_string "1 nan 0 0\n"));

  (* stacking + weight interpolation, exact values *)
  let base = [| 0.; 0.; 0.; 10.; 0.; 0.; 20.; 0.; 0. |] in
  let a = parse_target_string ~name:"a" "0 2 0 0\n1 0 4 0\n" in
  let b = parse_target_string ~name:"b" "1 0 0 8\n2 1 1 1\n" in
  let out = eval ~base [ (a, 0.5); (b, 0.25) ] in
  check "stacked eval exact"
    (out = [| 1.; 0.; 0.; 10.; 2.; 2.; 20.25; 0.25; 0.25 |]);
  let out0 = eval ~base [ (a, 0.); (b, 0.) ] in
  check "zero weights = base" (out0 = base);
  let out1 = eval ~base [ (a, 1.) ] in
  check "full weight" (out1.(0) = 2. && out1.(4) = 4.);
  expect_error "index out of range" (fun () ->
    ignore (eval ~base [ (parse_target_string "9 1 0 0\n", 1.) ]));
  expect_error "non-finite weight" (fun () ->
    ignore (eval ~base [ (a, nan) ]));

  (* spec + registry on a temp tree *)
  let dir = Filename.temp_file "morphreg" "" in
  Sys.remove dir; Unix.mkdir dir 0o755;
  Unix.mkdir (Filename.concat dir "nose") 0o755;
  let write p s =
    let oc = open_out p in output_string oc s; close_out oc in
  write (Filename.concat dir "nose/nose-width-incr.target") "0 3 0 0\n";
  write (Filename.concat dir "chin.target") "2 0 0 5\n";
  let reg = load_dir dir in
  check "registry names"
    (List.mem "nose/nose-width-incr" (registry_names reg)
     && List.mem "nose-width-incr" (registry_names reg)
     && List.mem "chin" (registry_names reg));
  let (_, out) = eval_spec reg ~base "nose-width-incr=0.5, chin=2" in
  check "spec eval clamps to [0,1]"
    (out.(0) = 1.5 && out.(8) = 5.);
  expect_error "unknown target loud" (fun () ->
    ignore (eval_spec reg ~base "nope=1"));
  expect_error "bad spec loud" (fun () ->
    ignore (parse_spec "nose-width-incr"));

  (* v3 bridge *)
  let verts = [| Math.v3 0. 0. 0.; Math.v3 1. 0. 0.; Math.v3 2. 0. 0. |] in
  let p = compile ~nv:3 [ a; b ] in
  let vout = apply_v3 p ~verts ~weights:[| 1.; 1. |] in
  check "v3 bridge" (vout.(1).Math.y = 4. && vout.(1).Math.z = 8.);

  (* differential + speed: MakeHuman-scale synthetic plan.
     nv=19158 (base mesh), 200 targets x ~2000 entries. *)
  let nv = 19158 and nt = 200 and per = 2000 in
  let rng = Random.State.make [| 42 |] in
  let base = Array.init (3 * nv) (fun _ -> Random.State.float rng 2. -. 1.) in
  let targets = List.init nt (fun s ->
    let seen = Hashtbl.create per in
    let idx = ref [] in
    while List.length !idx < per do
      let v = Random.State.int rng nv in
      if not (Hashtbl.mem seen v) then
        (Hashtbl.replace seen v (); idx := v :: !idx)
    done;
    let idx = Array.of_list (List.sort compare !idx) in
    { name = Printf.sprintf "synth%d" s; idx;
      delta = Array.init (3 * per)
          (fun _ -> Random.State.float rng 0.02 -. 0.01) }) in
  let weights = Array.init nt (fun _ -> Random.State.float rng 1.) in
  let t0 = Unix.gettimeofday () in
  let plan = compile ~nv targets in
  let t1 = Unix.gettimeofday () in
  let out_c = apply plan ~base ~weights in
  let t2 = Unix.gettimeofday () in
  let out_o = apply_ocaml plan ~base ~weights in
  let t3 = Unix.gettimeofday () in
  check "C bit-exact vs OCaml reference" (out_c = out_o);
  (* re-eval with new weights: slider path *)
  let reps = 20 in
  let t4 = Unix.gettimeofday () in
  for _ = 1 to reps do ignore (apply plan ~base ~weights) done;
  let t5 = Unix.gettimeofday () in
  Printf.printf
    "plan: nv=%d targets=%d entries=%d compile=%.1fms \
     eval_c=%.2fms eval_ocaml=%.2fms reeval_c=%.2fms/eval\n"
    nv nt (plan_entries plan)
    ((t1 -. t0) *. 1000.) ((t2 -. t1) *. 1000.)
    ((t3 -. t2) *. 1000.) ((t5 -. t4) *. 1000. /. float reps);
  if !failures > 0 then (Printf.printf "%d FAILURES\n" !failures; exit 1);
  print_endline "MORPH_TEST_OK"
