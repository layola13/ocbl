(* OCaml constraint engine tests; Python oracle comparison is driven
   by test_constraint_ocaml.py (same PASS/FAIL/UNKNOWN/NA counts). *)
open Constraint_engine

let assert_ name cond =
  if not cond then begin
    Printf.eprintf "FAIL %s\n" name; exit 1
  end

let () =
  let manual = Sys.argv.(1) and supplement = Sys.argv.(2)
  and scene_path = Sys.argv.(3) in
  (* registry: 248 base, 341 total / 23 cats, corrections I1-I12 *)
  let base = parse_registry manual in
  assert_ "base248" (List.length base = 248);
  let rules = build_registry manual supplement in
  assert_ "total341" (List.length rules = 341);
  let cats = List.sort_uniq compare (List.map (fun (r : rule) -> r.cat) rules) in
  assert_ "cats23" (List.length cats = 23);
  assert_ "table_a18" (table_a_rows = 18);
  let by id = List.find (fun r -> r.id = id) rules in
  assert_ "i1" ((by "06.04a").severity = "P0"
                && (by "06.04b").severity = "P1"
                && not (List.exists (fun r -> r.id = "06.04") rules));
  assert_ "i3" ((by "16.03a").severity = "P0"
                && (by "15.04a").severity = "P0");
  assert_ "i7" ((by "18.12").severity = "P0");
  assert_ "i2" (not (auto_repair_allowed (by "03.02")));
  assert_ "i4" (contains (by "17.04").condition "凸窗");
  assert_ "i9" (contains (by "10.03").params "坡度基准点"
                && pipe_slope_datum (0.,0.,1.) (1.,0.,0.) 0.05 None
                   = None);
  (* I6 stage / conditional severity through Engine *)
  let eng0 = make_engine rules [] [] in
  let scene = Obj [("contract", Obj [("project",
                    Obj [("stage", Str "设计")])]);
                   ("wet_or_elderly", Bool true)] in
  let (res, _) = evaluate eng0 scene () in
  let sev id = (List.find (fun r -> r.rule = id) res).severity in
  assert_ "i6a" (sev "09.14" = "P1" && sev "15.09" = "P0");
  let scene2 = Obj [("contract", Obj [("project",
                     Obj [("stage", Str "验收")])])] in
  let (res2, _) = evaluate eng0 scene2 () in
  assert_ "i6b" ((List.find (fun r -> r.rule = "09.14") res2).severity
                 = "P0");
  (* no checkers: everything UNKNOWN, never fake PASS *)
  let s = summarise res in
  let count st = List.assoc st s.by_status in
  assert_ "nochecker" (s.total = 341 && count Pass = 0 && count Fail = 0
                       && count Unknown = 341 && count Na = 0
                       && s.executable_count = 0);
  (* locked repair candidate rejected *)
  let (acc, conf) = repair_trial eng0 (Obj [])
      (Obj [("rule", Str "05.02"); ("locked", Bool true)])
      (fun sc _ -> sc) in
  assert_ "locked" (not acc && conf <> []);
  (* primitives, oracle T01/T02/T12 + samples *)
  assert_ "t01" (List.map (fun v -> cmp_min v 800.0) [799.;800.;801.]
                 = [Fail; Pass; Pass]);
  assert_ "t02" (cmp_min ~uncertainty:2.0 800.0 800.0 = Unknown);
  assert_ "t12" ((match pipe_slope (0.,0.,0.100) (1.,0.,0.070) with
                   | Some v -> v > 0.0 | None -> false)
                 && (match pipe_slope (1.,0.,0.070) (2.,0.,0.080) with
                     | Some v -> v < 0.0 | None -> false));
  assert_ "drainage" (drainage_check [[3.;2.];[2.;1.]] [(1,1)] = []
                      && drainage_check [[3.;1.];[2.;2.]] [(1,1)]
                         = [(0,1); (1,0)]);
  let (unsup, cycles) = support_trace
      [("a","b"); ("b","a"); ("c","floor")] ["floor"] in
  assert_ "support" (cycles <> [] && unsup = []);
  let (st, hit, _) = swept_sector_hit (0.,0.) 0.9 0.0 1.57
      [("box", (0.4,0.4,0.6,0.6))] () in
  assert_ "swept" (st = Fail
                   && (match hit with Some ("box", _) -> true
                       | _ -> false));
  let (st, length, _) = grid_path (0.,0.,4.,4.)
      [(1.9,0.,2.1,3.0)] (0.5,2.) (3.5,2.) () in
  assert_ "grid" (st = Pass && length > 3.0);
  (* PASS with missing evidence downgrades to UNKNOWN *)
  let eng = make_engine rules
      [("01.01", fun _ -> partial Pass ~missing:["x"])] [] in
  let (res, _) = evaluate eng (Obj []) () in
  assert_ "downgrade"
    ((List.find (fun r -> r.rule = "01.01") res).status = Unknown);
  (* tiers *)
  let (tier, tres, _, _) = solve eng (Obj []) ~tier:"fast" () in
  assert_ "tier" (tier = "极速" && List.length tres = 341);
  (* concealed film checker: 63 rules from exported scene *)
  let scene = parse_json (read_file scene_path) in
  let results = Concealed.run scene in
  let passes = List.length (List.filter (fun (_, ok, _) -> ok) results) in
  List.iter (fun (name, ok, measured) ->
    Printf.printf "%s %s %s\n" (if ok then "PASS" else "FAIL")
      name measured) results;
  Printf.printf "CONCEALED %d/%d PASS\n" passes (List.length results);
  Printf.printf "REGISTRY total=341 pass=%d fail=%d unknown=%d na=%d\n"
    (count Pass) (count Fail) (count Unknown) (count Na);
  if passes <> List.length results then exit 1;
  (* data-driven pack: thresholds/rules from JSON, not code *)
  if Array.length Sys.argv > 4 then begin
    let pack = Pack.load_file Sys.argv.(4) in
    let pres = Pack.evaluate pack scene in
    List.iter (fun (id, name, st, measured) ->
      Printf.printf "PACK %s %s %s %s\n" id
        (string_of_status st) name measured) pres;
    assert_ "pack_all_pass"
      (List.for_all (fun (_, _, st, _) -> st = Pass) pres);
    (* tightening a threshold in data flips the gate to FAIL *)
    let strict = { pack with Pack.thresholds =
      ("ao_taps_min", 999.0) :: pack.Pack.thresholds } in
    let sres = Pack.evaluate strict scene in
    assert_ "pack_threshold_data_driven"
      (List.exists (fun (id, _, st, _) ->
         id = "pack.ao.taps" && st = Fail) sres);
    (* missing field is UNKNOWN, never PASS *)
    let mres = Pack.evaluate pack (Obj []) in
    assert_ "pack_missing_unknown"
      (List.for_all (fun (_, _, st, _) -> st = Unknown) mres);
    Printf.printf "PACK %s rules=%d\n" pack.Pack.name
      (List.length pack.Pack.rules)
  end;
  print_endline "OCAML_CONSTRAINT_OK"
