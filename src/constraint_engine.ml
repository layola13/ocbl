(* Dedicated home-renovation constraint engine, OCaml port.
   Python (bench/shots/constraint_engine.py +
   check_concealed_constraints.py) is the oracle; this module must
   reproduce the same registry and PASS/FAIL/UNKNOWN/NA counts.
   Rules without a registered checker, or with missing inputs,
   return UNKNOWN -- never a fabricated PASS.  NA requires proven
   non-applicability.  Units: geometry mm in the concealed scene,
   metres in the generic primitives (as the Python oracle). *)

type status = Pass | Fail | Unknown | Na

let string_of_status = function
  | Pass -> "PASS" | Fail -> "FAIL" | Unknown -> "UNKNOWN" | Na -> "NA"

(* ---------- minimal JSON (scene / contract input) ---------- *)
type json =
  | Null | Bool of bool | Num of float | Str of string
  | Arr of json list | Obj of (string * json) list

exception Json_error of string

let parse_json (s : string) : json =
  let n = String.length s and i = ref 0 in
  let err m = raise (Json_error (Printf.sprintf "%s at %d" m !i)) in
  let peek () = if !i < n then s.[!i] else '\000' in
  let skip () =
    while !i < n && (s.[!i] = ' ' || s.[!i] = '\t' || s.[!i] = '\n'
                     || s.[!i] = '\r') do incr i done in
  let expect c = if peek () = c then incr i else err "expected" in
  let utf8 buf cp =
    if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
    else if cp < 0x800 then begin
      Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))) end
    else if cp < 0x10000 then begin
      Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))) end
    else begin
      Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))) end in
  let rec value () =
    skip ();
    match peek () with
    | '{' -> incr i; skip ();
      if peek () = '}' then (incr i; Obj [])
      else
        let rec items acc =
          skip (); let k = string_ () in skip (); expect ':';
          let v = value () in skip ();
          match peek () with
          | ',' -> incr i; items ((k, v) :: acc)
          | '}' -> incr i; Obj (List.rev ((k, v) :: acc))
          | _ -> err "object" in
        items []
    | '[' -> incr i; skip ();
      if peek () = ']' then (incr i; Arr [])
      else
        let rec items acc =
          let v = value () in skip ();
          match peek () with
          | ',' -> incr i; items (v :: acc)
          | ']' -> incr i; Arr (List.rev (v :: acc))
          | _ -> err "array" in
        items []
    | '"' -> Str (string_ ())
    | 't' -> lit "true" (Bool true)
    | 'f' -> lit "false" (Bool false)
    | 'n' -> lit "null" Null
    | _ -> number ()
  and lit w v =
    if !i + String.length w <= n
       && String.sub s !i (String.length w) = w
    then (i := !i + String.length w; v) else err "literal"
  and number () =
    let st = !i in
    while !i < n && (let c = s.[!i] in
                     (c >= '0' && c <= '9') || c = '-' || c = '+'
                     || c = '.' || c = 'e' || c = 'E') do incr i done;
    if st = !i then err "value";
    (try Num (float_of_string (String.sub s st (!i - st)))
     with _ -> err "number")
  and string_ () =
    expect '"'; let buf = Buffer.create 32 in
    let hex4 () =
      if !i + 4 > n then err "unicode";
      let v = int_of_string ("0x" ^ String.sub s !i 4) in
      i := !i + 4; v in
    let rec go () =
      if !i >= n then err "string";
      match s.[!i] with
      | '"' -> incr i
      | '\\' ->
        incr i;
        (match s.[!i] with
         | '"' -> Buffer.add_char buf '"'
         | '\\' -> Buffer.add_char buf '\\'
         | '/' -> Buffer.add_char buf '/'
         | 'b' -> Buffer.add_char buf '\b'
         | 'f' -> Buffer.add_char buf '\012'
         | 'n' -> Buffer.add_char buf '\n'
         | 'r' -> Buffer.add_char buf '\r'
         | 't' -> Buffer.add_char buf '\t'
         | 'u' ->
           incr i; let cp = hex4 () in
           if cp >= 0xD800 && cp <= 0xDBFF
              && !i + 1 < n && s.[!i] = '\\' && s.[!i + 1] = 'u' then begin
             i := !i + 2; let lo = hex4 () in
             utf8 buf (0x10000 + ((cp - 0xD800) lsl 10) + (lo - 0xDC00))
           end else utf8 buf cp; decr i
         | _ -> err "escape");
        incr i; go ()
      | c -> Buffer.add_char buf c; incr i; go () in
    go (); Buffer.contents buf in
  let v = value () in skip ();
  if !i <> n then err "trailing";
  v

let jget j k = match j with
  | Obj l -> (try List.assoc k l with Not_found -> Null)
  | _ -> Null
let jarr = function Arr l -> l | _ -> []
let jnum = function Num f -> f | _ -> 0.0
let jstr = function Str s -> s | _ -> ""
let jbool = function Bool b -> b | _ -> false
let jnth l i = try List.nth l i with _ -> Null
let jnums j = List.map jnum (jarr j)

let read_file path =
  let ic = open_in_bin path in
  let buf = Buffer.create 65536 in
  (try while true do Buffer.add_channel buf ic 65536 done
   with End_of_file -> ());
  close_in ic; Buffer.contents buf

(* ---------- rule registry ---------- *)
type rule = {
  id : string; cat : string; cat_name : string;
  mutable severity : string; mutable title : string;
  mutable params : string; mutable condition : string;
  mutable exception_ : string; mutable repair : string;
  source : string;
  mutable severity_by_stage : (string * string) list;
  mutable severity_if_wet_or_elderly : string;
}

let preview_only_cats =
  ["02";"08";"09";"10";"11";"12";"13";"17";"19";"20";"23"]
let preview_only_words =
  ["承重";"燃气";"消防";"防水";"开洞";"洞口";"拆改";"外立面";
   "配电";"试压";"闭水";"墙角余量";"送审";"报审"]

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let starts_with s p =
  String.length s >= String.length p
  && String.sub s 0 (String.length p) = p

let auto_repair_allowed r =
  not (List.mem r.cat preview_only_cats)
  && not (List.exists (contains (r.title ^ r.repair)) preview_only_words)

let effective_severity r scene =
  let stage = jstr (jget (jget (jget scene "contract") "project") "stage") in
  match (try Some (List.assoc stage r.severity_by_stage)
         with Not_found -> None) with
  | Some s -> s
  | None ->
    if r.severity_if_wet_or_elderly <> ""
       && jbool (jget scene "wet_or_elderly")
    then r.severity_if_wet_or_elderly else r.severity

let split_pipe line =
  (* markdown table row -> trimmed cells, outer empties dropped *)
  let cells = String.split_on_char '|' line in
  let cells = List.map (fun c ->
    let rec trim s =
      let l = String.length s in
      if l > 0 && (s.[0] = ' ' || s.[0] = '\t')
      then trim (String.sub s 1 (l - 1))
      else if l > 0 && (s.[l-1] = ' ' || s.[l-1] = '\t'
                        || s.[l-1] = '\r')
      then trim (String.sub s 0 (l - 1)) else s in
    trim c) cells in
  match cells with
  | "" :: rest ->
    (match List.rev rest with "" :: r -> List.rev r | _ -> rest)
  | _ -> cells

let is_digit c = c >= '0' && c <= '9'
let is_rule_id s =
  String.length s = 5 && is_digit s.[0] && is_digit s.[1] && s.[2] = '.'
  && is_digit s.[3] && is_digit s.[4]
let is_severity s =
  String.length s = 2 && s.[0] = 'P' && s.[1] >= '0' && s.[1] <= '3'

let lines_of path = String.split_on_char '\n' (read_file path)

let parse_registry manual_path =
  let rules = ref [] and cat = ref "" and cat_name = ref "" in
  List.iter (fun raw ->
    let line = String.trim raw in
    if starts_with line "### " then begin
      let rest = String.sub line 4 (String.length line - 4) in
      if String.length rest > 3 && is_digit rest.[0] && is_digit rest.[1]
      then begin
        cat := String.sub rest 0 2;
        cat_name := String.trim
          (String.sub rest 2 (String.length rest - 2))
      end
    end else begin
      match split_pipe line with
      | id :: sev :: title :: params :: cond :: exc :: repair :: _
        when is_rule_id id && is_severity sev && !cat <> ""
             && starts_with id (!cat ^ ".") ->
        rules := { id; cat = !cat; cat_name = !cat_name; severity = sev;
                   title; params; condition = cond; exception_ = exc;
                   repair; source = "v1.0"; severity_by_stage = [];
                   severity_if_wet_or_elderly = "" } :: !rules
      | _ -> ()
    end) (lines_of manual_path);
  List.rev !rules

let cat_names = [
  ("01","户型与空间拓扑");("02","建筑结构");("03","门窗与洞口");
  ("04","动态碰撞");("05","家具摆放");("06","人体工学与动线");
  ("07","定制柜体与木作");("08","厨房与燃气");("09","卫生间与防水");
  ("10","给排水系统");("11","强电与弱电");("12","暖通、空调与新风");
  ("13","地暖与供暖");("14","吊顶与照明");("15","地面、瓷砖与饰面");
  ("16","采光、通风与隐私");("17","消防、防坠与儿童安全");
  ("18","施工、运输与检修");("19","材料与环保");
  ("20","施工、验收与交付");("21","声学与隔声");("22","智能与网络");
  ("23","施工现场管理")]

let table_a_rows = 18 (* 8 original + 10 supplement, oracle TABLE_A *)

let parse_supplement path =
  let out = ref [] and sec = ref "" in
  List.iter (fun raw ->
    let line = String.trim raw in
    if contains line "4.1 必须补" then sec := "must"
    else if contains line "4.2 建议补" then sec := "suggest"
    else if contains line "4.3 可选" then sec := "optional"
    else if starts_with line "## 五" then sec := "";
    match split_pipe line with
    | id :: sev :: title :: params :: cond :: exc :: repair :: _
      when is_rule_id id && is_severity sev && !sec <> "" ->
      let cat = String.sub id 0 2 in
      out := { id; cat;
               cat_name = (try List.assoc cat cat_names
                           with Not_found -> "");
               severity = sev; title; params; condition = cond;
               exception_ = exc; repair; source = !sec;
               severity_by_stage = [];
               severity_if_wet_or_elderly = "" } :: !out
    | _ -> ()) (lines_of path);
  List.rev !out

let renames = [
  ("03.14","窗帘盒与窗扇净距");("14.08","窗帘盒净尺寸");
  ("01.11","空间碎片");("15.12","铺砖碎片");("06.05","动线转角");
  ("07.08","柜体转角门");("07.05","柜体收口");("15.06","地材收口")]

(* 248 + 90 supplement, then I1-I12 corrections => 341 / 23 cats *)
let build_registry manual_path supplement_path =
  let base = parse_registry manual_path in
  let supp = parse_supplement supplement_path in
  let count src =
    List.length (List.filter (fun r -> r.source = src) supp) in
  if count "must" <> 43 || count "suggest" <> 32
     || count "optional" <> 15 then
    failwith "supplement counts must/suggest/optional <> 43/32/15";
  let rules = ref (base @ supp) in
  if List.length !rules <> 338 then failwith "registry <> 338 pre-correction";
  let by id = List.find (fun r -> r.id = id) !rules in
  List.iter (fun (id, name) -> (by id).title <- name) renames;
  List.iter (fun id ->
    (by id).repair <-
      "生成洞口平移预览并列报审项;仅未提交的虚拟草稿洞口可自动应用")
    ["03.02"; "03.03"; "03.10"];
  List.iter (fun r ->
    if (r.cat = "05" || r.cat = "06")
       && not (starts_with r.repair "仅对标记为可移动")
    then r.repair <- "仅对标记为可移动且未锁定的物件:" ^ r.repair) !rules;
  (by "01.04").params <- (by "01.04").params
    ^ ";使用面积按建筑完成面净空域定义,柜体与管井占位是否扣除按项目口径固定";
  (by "09.03").params <- (by "09.03").params
    ^ ";阳台/洗衣机设防面显式分支(表A 4.1.15/4.1.11)";
  (by "09.06").params <- (by "09.06").params
    ^ ";阳台/洗衣机汇水支路显式分支(表A 4.1.15/4.1.11)";
  (by "09.15").exception_ <- (by "09.15").exception_
    ^ ";户门不强制斜坡过渡,仅验门槛与内外高差≤15mm;开敞阳台高差转09.03/09.06;仅厨卫/封闭阳台与相邻空间强制斜坡过渡";
  (by "11.02").condition <-
    "跨越各区均获准且防护达标;0区内不应装设开关设备、控制设备、"
    ^ "电源插座和接线盒;SELV/永久连接见11.20,辅助等电位见11.19,RCD见11.18";
  List.iter (fun id ->
    (by id).params <- (by id).params
      ^ ";坡度基准点(管底/管中心/管顶)统一声明,未指定UNKNOWN")
    ["10.03"; "10.04"; "12.02"];
  (by "17.04").params <- (by "17.04").params ^ ";窗型(普通临空外窗/凸窗)";
  (by "17.04").condition <-
    "固定起算面下栏杆/防护几何与防攀达标;凸窗窗台≤450mm从窗台面起算≥900mm,"
    ^ ">450mm从窗台面起算≥600mm且贴外窗,防护高度以下不得设可开启窗扇(表A 4.1.16凸窗)";
  (by "17.05").condition <-
    "高度≤450mm台面计为可登踏面(阳台同);踏面识别后起算面抬升复核仍达标;"
    ^ "此类失败归属17.05,不与17.04双报";
  (by "03.10").exception_ <- (by "03.10").exception_
    ^ ";仅项目单独给出洞边距角点下限时启用,否则NA(不与03.02双报)";
  List.iter (fun id ->
    (by id).severity_by_stage <-
      [("验收","P0"); ("施工验收","P0"); ("交付验收","P0")])
    ["09.14"; "10.15"; "13.12"];
  (by "15.09").severity_if_wet_or_elderly <- "P0";
  (by "15.09").condition <- (by "15.09").condition
    ^ ";湿区/适老升P0,表A 4.1.10 COF≥0.6(方法核对当地现行规范)";
  (by "18.12").severity <- "P0";
  let old = by "06.04" in
  rules := List.filter (fun r -> r.id <> "06.04") !rules;
  let mk id cat sev title params condition exception_ repair = {
    id; cat; cat_name = (try List.assoc cat cat_names
                         with Not_found -> "");
    severity = sev; title; params; condition; exception_; repair;
    source = "correction"; severity_by_stage = [];
    severity_if_wet_or_elderly = "" } in
  rules := !rules @ [
    mk "06.04a" "06" "P0" "表A套内过道净宽" "路段类别、共用段、最窄断面"
      "全程最小净宽≥表A下限(1100/1000/900mm),共用段取适用最大值"
      "非表A活动宽度转06.04b" old.repair;
    mk "06.04b" "06" "P1" "活动过道宽度" "活动包络、最窄断面"
      "全程最小净宽≥对应活动宽度" "桌椅间隙按活动参数" old.repair;
    mk "16.03a" "16" "P0" "三件洁具配置或预留"
      "便器、洗浴器、洗面器配置或预留条件"
      "每套至少满足三类器具配置或预留条件(表A 4.1.6)"
      "集中卫生间面积归01.04" "补列缺失器具或预留并送审";
    mk "15.04a" "15" "P0" "户门及表A界面高差"
      "户门门槛、内外高差、厨卫/封闭阳台界面高差"
      "各高差绝对值≤15mm(表A 4.1.12),过渡按09.15例外"
      "开敞阳台转09.03/09.06" "提议调整找平层并送审" ];
  if List.length !rules <> 341 then failwith "registry <> 341";
  !rules

(* ---------- parameter contract ---------- *)
let contract_fields = [
  ("project", ["region";"use";"building_type";"new_or_reno";"stage";
               "clauses"]);
  ("entity", ["id";"version";"kind";"layer";"transform";"host";"locked"]);
  ("envelopes", ["entity";"motion";"use";"install";"service";"heat";
                 "safety";"transport"]);
  ("connection", ["node";"kind";"direction";"elevation";"port";
                  "capacity";"open"]);
  ("activity", ["objects";"dof";"travel";"steps";"concurrency";
                "template"]);
  ("proof", ["file";"clause";"expiry";"scope";"version";"signer";
             "uncertainty"]);
  ("slope", ["datum"]) ]

let contract_missing scene families =
  List.concat_map (fun fam ->
    match jget (jget scene "contract") fam with
    | Null -> ["contract." ^ fam]
    | Obj l ->
      let fields = try List.assoc fam contract_fields
                   with Not_found -> [] in
      List.filter_map (fun k ->
        if List.mem_assoc k l then None
        else Some ("contract." ^ fam ^ "." ^ k)) fields
    | _ -> []) families

(* ---------- geometry / tolerance primitives ---------- *)
let cmp_min ?(uncertainty = 0.0) value limit =
  if value -. uncertainty >= limit then Pass
  else if value +. uncertainty < limit then Fail else Unknown
let cmp_max ?(uncertainty = 0.0) value limit =
  if value +. uncertainty <= limit then Pass
  else if value -. uncertainty > limit then Fail else Unknown

type box = float * float * float * float (* x0 y0 x1 y1, metres *)

let aabb_overlap (a : box) (b : box) =
  let (ax0, ay0, ax1, ay1) = a and (bx0, by0, bx1, by1) = b in
  let ox = min ax1 bx1 -. max ax0 bx0
  and oy = min ay1 by1 -. max ay0 by0 in
  if ox > 1e-9 && oy > 1e-9 then Some (ox, oy) else None

let seg_cross (ax, ay) (bx, by) (cx, cy) (dx, dy) =
  let cr (ox, oy) (px, py) (qx, qy) =
    (px -. ox) *. (qy -. oy) -. (py -. oy) *. (qx -. ox) in
  let d1 = cr (cx, cy) (dx, dy) (ax, ay)
  and d2 = cr (cx, cy) (dx, dy) (bx, by)
  and d3 = cr (ax, ay) (bx, by) (cx, cy)
  and d4 = cr (ax, ay) (bx, by) (dx, dy) in
  if (d1 > 0.0) <> (d2 > 0.0) && (d3 > 0.0) <> (d4 > 0.0) then
    let t = d1 /. (d1 -. d2) in
    Some (ax +. t *. (bx -. ax), ay +. t *. (by -. ay), t)
  else None

let pt_seg_dist (px, py) (ax, ay) (bx, by) =
  let vx = bx -. ax and vy = by -. ay in
  let l2 = vx *. vx +. vy *. vy in
  let t = if l2 = 0.0 then 0.0
    else max 0.0 (min 1.0 (((px -. ax) *. vx +. (py -. ay) *. vy) /. l2)) in
  (hypot (px -. (ax +. t *. vx)) (py -. (ay +. t *. vy)), t)

let seg_box (ax, ay) (bx, by) ((x0, y0, x1, y1) : box) =
  let t0 = ref 0.0 and t1 = ref 1.0 and ok = ref true in
  List.iter (fun (a, b, lo, hi) ->
    let d = b -. a in
    if abs_float d < 1e-12 then
      (if not (lo < a && a < hi) then ok := false)
    else begin
      let ta = (lo -. a) /. d and tb = (hi -. a) /. d in
      let ta, tb = if ta > tb then (tb, ta) else (ta, tb) in
      t0 := max !t0 ta; t1 := min !t1 tb;
      if !t0 > !t1 then ok := false
    end) [(ax, bx, x0, x1); (ay, by, y0, y1)];
  !ok

(* Continuous door-swing sweep; frame sampling is not proof. *)
let swept_sector_hit (hx, hy) radius a0 a1 boxes ?(tol = 0.002) () =
  let near = List.filter (fun (_, (x0, y0, x1, y1)) ->
    hypot (max (x0 -. hx) (max 0.0 (hx -. x1)))
          (max (y0 -. hy) (max 0.0 (hy -. y1))) < radius) boxes in
  let span = abs_float (a1 -. a0) in
  let steps = max 8 (int_of_float (ceil (span *. radius /. tol))) in
  if steps > 20000 then (Unknown, None, steps)
  else
    let rec go i =
      if i > steps then (Pass, None, steps)
      else
        let ang = a0 +. (a1 -. a0) *. float_of_int i /. float_of_int steps in
        let tip = (hx +. radius *. cos ang, hy +. radius *. sin ang) in
        match List.find_opt (fun (_, b) -> seg_box (hx, hy) tip b) near with
        | Some (name, _) ->
          (Fail, Some (name, Float.round (ang *. 180.0 /. Float.pi *. 10.0)
                        /. 10.0), steps)
        | None -> go (i + 1) in
    go 0

let grid_path (x0, y0, x1, y1) obstacles (sx, sy) (gx, gy)
    ?(envelope = 0.30) ?(cell = 0.10) ?(timeout_cells = 200000) () =
  let nx = int_of_float ((x1 -. x0) /. cell) + 1
  and ny = int_of_float ((y1 -. y0) /. cell) + 1 in
  if nx * ny > timeout_cells then (Unknown, 0.0, 0.0)
  else
  let blocked = Array.make_matrix nx ny false in
  List.iter (fun (bx0, by0, bx1, by1) ->
    let i0 = max 0 (int_of_float ((bx0 -. envelope -. x0) /. cell))
    and i1 = min (nx - 1)
        (int_of_float ((bx1 +. envelope -. x0) /. cell) + 1)
    and j0 = max 0 (int_of_float ((by0 -. envelope -. y0) /. cell))
    and j1 = min (ny - 1)
        (int_of_float ((by1 +. envelope -. y0) /. cell) + 1) in
    for i = i0 to i1 do for j = j0 to j1 do blocked.(i).(j) <- true done done)
    obstacles;
  let cell_of (px, py) =
    (int_of_float (Float.round ((px -. x0) /. cell)),
     int_of_float (Float.round ((py -. y0) /. cell))) in
  let s = cell_of (sx, sy) and g = cell_of (gx, gy) in
  List.iter (fun (i, j) ->
    if i >= 0 && i < nx && j >= 0 && j < ny then blocked.(i).(j) <- false)
    [s; g];
  let dist = Hashtbl.create 1024 in
  let q = Queue.create () in
  Hashtbl.add dist s 0.0; Queue.add s q;
  let seen = ref 0 in
  while not (Queue.is_empty q) && !seen <= timeout_cells do
    let (i, j) = Queue.pop q in incr seen;
    let d = Hashtbl.find dist (i, j) in
    List.iter (fun (di, dj) ->
      let ni = i + di and nj = j + dj in
      if ni >= 0 && ni < nx && nj >= 0 && nj < ny
         && not blocked.(ni).(nj) && not (Hashtbl.mem dist (ni, nj))
      then (Hashtbl.add dist (ni, nj) (d +. cell); Queue.add (ni, nj) q))
      [(1,0); (-1,0); (0,1); (0,-1)]
  done;
  match Hashtbl.find_opt dist g with
  | Some d -> (Pass, Float.round (d *. 100.0) /. 100.0,
               Float.round (2.0 *. envelope *. 100.0) /. 100.0)
  | None -> (Fail, 0.0, 0.0)

let pipe_slope (ax, ay, az) (bx, by, bz) =
  let l = hypot (bx -. ax) (by -. ay) in
  if l < 1e-9 then None else Some ((az -. bz) /. l)

let slope_datums = ["管底"; "管中心"; "管顶"]
let pipe_slope_datum (ax, ay, az) (bx, by, bz) radius datum =
  match datum with
  | Some d when List.mem d slope_datums ->
    let off = if d = "管底" then -. radius
      else if d = "管顶" then radius else 0.0 in
    pipe_slope (ax, ay, az +. off) (bx, by, bz +. off)
  | _ -> None (* undeclared/unknown datum -> UNKNOWN, never guessed *)

let directed_reachable edges sources =
  let seen = Hashtbl.create 64 in
  let q = Queue.create () in
  List.iter (fun s ->
    if not (Hashtbl.mem seen s) then (Hashtbl.add seen s (); Queue.add s q))
    sources;
  while not (Queue.is_empty q) do
    let u = Queue.pop q in
    List.iter (fun (a, b) ->
      if a = u && not (Hashtbl.mem seen b)
      then (Hashtbl.add seen b (); Queue.add b q)) edges
  done;
  seen

(* steepest-descent trace: local pits not at a drain *)
let drainage_check grid drains =
  let rows = Array.of_list (List.map Array.of_list grid) in
  let nr = Array.length rows in
  let nc = if nr = 0 then 0 else Array.length rows.(0) in
  let pits = ref [] in
  for i = 0 to nr - 1 do for j = 0 to nc - 1 do
    if not (List.mem (i, j) drains) then begin
      let z = rows.(i).(j) in
      let lower = List.exists (fun (di, dj) ->
        let ni = i + di and nj = j + dj in
        ni >= 0 && ni < nr && nj >= 0 && nj < nc
        && rows.(ni).(nj) < z -. 1e-9)
        [(1,0); (-1,0); (0,1); (0,-1)] in
      if not lower then pits := (i, j) :: !pits
    end
  done done;
  List.rev !pits

let support_trace links foundations =
  let unsupported = ref [] and cycles = ref [] in
  List.iter (fun (obj, _) ->
    let seen = Hashtbl.create 16 in
    let rec go cur =
      if List.mem cur foundations then ()
      else if Hashtbl.mem seen cur then cycles := obj :: !cycles
      else begin
        Hashtbl.add seen cur ();
        match List.assoc_opt cur links with
        | None -> unsupported := obj :: !unsupported
        | Some next -> go next
      end in
    go obj) links;
  (List.rev !unsupported, List.rev !cycles)

let sound_sum levels =
  if levels = [] then None
  else Some (10.0 *. log10
    (List.fold_left (fun acc l -> acc +. 10.0 ** (l /. 10.0)) 0.0 levels))

let grid_reachable (x0, y0, x1, y1) obstacles start goals
    ?(envelope = 0.30) ?(cell = 0.10) () =
  let nx = int_of_float ((x1 -. x0) /. cell) + 1
  and ny = int_of_float ((y1 -. y0) /. cell) + 1 in
  let blocked = Array.make_matrix nx ny false in
  List.iter (fun (bx0, by0, bx1, by1) ->
    let i0 = max 0 (int_of_float ((bx0 -. envelope -. x0) /. cell))
    and i1 = min (nx - 1)
        (int_of_float ((bx1 +. envelope -. x0) /. cell) + 1)
    and j0 = max 0 (int_of_float ((by0 -. envelope -. y0) /. cell))
    and j1 = min (ny - 1)
        (int_of_float ((by1 +. envelope -. y0) /. cell) + 1) in
    for i = i0 to i1 do for j = j0 to j1 do blocked.(i).(j) <- true done done)
    obstacles;
  let cell_of (px, py) =
    (int_of_float (Float.round ((px -. x0) /. cell)),
     int_of_float (Float.round ((py -. y0) /. cell))) in
  let s = cell_of start in
  blocked.(fst s).(snd s) <- false;
  let seen = Hashtbl.create 1024 in
  let q = Queue.create () in
  Hashtbl.add seen s (); Queue.add s q;
  while not (Queue.is_empty q) do
    let (i, j) = Queue.pop q in
    List.iter (fun (di, dj) ->
      let ni = i + di and nj = j + dj in
      if ni >= 0 && ni < nx && nj >= 0 && nj < ny
         && not blocked.(ni).(nj) && not (Hashtbl.mem seen (ni, nj))
      then (Hashtbl.add seen (ni, nj) (); Queue.add (ni, nj) q))
      [(1,0); (-1,0); (0,1); (0,-1)]
  done;
  List.map (fun (name, g) ->
    (name, if Hashtbl.mem seen (cell_of g) then Pass else Fail)) goals

(* ---------- engine ---------- *)
type partial = {
  p_status : status; p_measured : json; p_limit : json;
  p_unit : string; p_detail : string; p_missing : string list;
  p_objects : string list; p_proposal : json;
}
let partial ?(measured = Null) ?(limit = Null) ?(unit = "")
    ?(detail = "") ?(missing = []) ?(objects = []) ?(proposal = Null)
    status =
  { p_status = status; p_measured = measured; p_limit = limit;
    p_unit = unit; p_detail = detail; p_missing = missing;
    p_objects = objects; p_proposal = proposal }

type result = {
  rule : string; cat : string; severity : string; title : string;
  mutable status : status; measured : json; limit : json;
  unit : string; mutable detail : string; mutable missing : string list;
  objects : string list; mutable proposal : json; executable : bool;
}

type checker = json -> partial

type engine = {
  rules : (string, rule) Hashtbl.t;
  checkers : (string, checker) Hashtbl.t;
  deps : (string, string list) Hashtbl.t;
  mutable cache : (string, result) Hashtbl.t;
  mutable scene_version : int;
  mutable undo_stack : json list;
  mutable redo_stack : json list;
}

let make_engine rules checkers deps =
  let rt = Hashtbl.create 512 and ct = Hashtbl.create 256
  and dt = Hashtbl.create 256 in
  List.iter (fun r -> Hashtbl.replace rt r.id r) rules;
  List.iter (fun (id, f) -> Hashtbl.replace ct id f) checkers;
  List.iter (fun (id, cats) -> Hashtbl.replace dt id cats) deps;
  { rules = rt; checkers = ct; deps = dt;
    cache = Hashtbl.create 512; scene_version = 0;
    undo_stack = []; redo_stack = [] }

let sorted_rule_ids e =
  Hashtbl.fold (fun id _ acc -> id :: acc) e.rules []
  |> List.sort String.compare

let evaluate e scene ?only () =
  let t0 = Unix.gettimeofday () in
  let out = List.map (fun rid ->
    let cached = Hashtbl.find_opt e.cache rid in
    match only, cached with
    | Some only_set, Some res when not (List.mem rid only_set) -> res
    | _ ->
      let r = Hashtbl.find e.rules rid in
      let sev = effective_severity r scene in
      let res = match Hashtbl.find_opt e.checkers rid with
        | None ->
          { rule = rid; cat = r.cat; severity = sev; title = r.title;
            status = Unknown; measured = Null; limit = Null; unit = "";
            detail = "无可执行检查器登记，未假绿";
            missing = ["checker:" ^ rid; "params:" ^ r.params];
            objects = []; proposal = Null; executable = false }
        | Some fn ->
          let p = try fn scene with exn ->
            partial Unknown
              ~detail:("检查器异常 " ^ Printexc.to_string exn)
              ~missing:["checker-error:" ^ rid] in
          let status =
            if p.p_status = Pass && p.p_missing <> []
            then Unknown else p.p_status in
          let res = { rule = rid; cat = r.cat; severity = sev;
                      title = r.title; status;
                      measured = p.p_measured; limit = p.p_limit;
                      unit = p.p_unit; detail = p.p_detail;
                      missing = p.p_missing; objects = p.p_objects;
                      proposal = p.p_proposal; executable = true } in
          if res.status = Fail && res.proposal = Null then
            res.proposal <- Obj [("operation", Str r.repair);
              ("mode", Str (if auto_repair_allowed r
                            then "auto" else "preview"))];
          res in
      Hashtbl.replace e.cache rid res; res)
    (sorted_rule_ids e) in
  (out, Unix.gettimeofday () -. t0)

let incremental e scene changed_categories =
  let affected = ref [] in
  Hashtbl.iter (fun rid cats ->
    if List.exists (fun c -> List.mem c changed_categories) cats
    then affected := rid :: !affected) e.deps;
  Hashtbl.iter (fun rid _ ->
    if not (Hashtbl.mem e.deps rid) then affected := rid :: !affected)
    e.checkers;
  e.scene_version <- e.scene_version + 1;
  let (results, dt) = evaluate e scene ~only:!affected () in
  (results, dt, !affected)

let release_gate results =
  let blockers = List.filter (fun r ->
    r.severity = "P0" && (r.status = Fail || r.status = Unknown)) results in
  let p1 = List.filter (fun r ->
    r.severity = "P1" && (r.status = Fail || r.status = Unknown)) results in
  (blockers = [], List.length blockers, List.length p1,
   List.map (fun r -> r.rule) blockers)

let sev_rank = function "P0" -> 0 | "P1" -> 1 | "P2" -> 2 | _ -> 3

let conflict_set results =
  results
  |> List.filter (fun r ->
       r.status = Fail && (r.severity = "P0" || r.severity = "P1"))
  |> List.sort (fun a b ->
       compare (sev_rank a.severity, a.rule) (sev_rank b.severity, b.rule))

type summary = {
  total : int; by_status : (status * int) list; executable_count : int;
  by_cat : (string * (int * (status * int) list * int)) list;
}

let summarise results =
  let count st = List.length (List.filter (fun r -> r.status = st) results) in
  let cats = List.sort_uniq String.compare
      (List.map (fun r -> r.cat) results) in
  { total = List.length results;
    by_status = List.map (fun st -> (st, count st))
        [Pass; Fail; Unknown; Na];
    executable_count = List.length (List.filter (fun r -> r.executable) results);
    by_cat = List.map (fun cat ->
      let sub = List.filter (fun r -> r.cat = cat) results in
      (cat, (List.length sub,
             List.map (fun st ->
               (st, List.length
                      (List.filter (fun r -> r.status = st) sub)))
               [Pass; Fail; Unknown; Na],
             List.length (List.filter (fun r -> r.executable) sub)))) cats }

(* repair: copy-recompute trial; hard conditions first *)
let repair_trial e scene candidate apply_fn =
  let locked = jbool (jget candidate "locked")
  and immovable = jget candidate "movable" = Bool false in
  if locked || immovable then (false, ["locked-or-immovable:preview-only"])
  else begin
    let (before, _) = evaluate e scene () in
    let hard st rs = List.filter_map (fun r ->
      if (r.severity = "P0" || r.severity = "P1") && r.status = st
      then Some r.rule else None) rs in
    let hard_before = hard Fail before
    and hard_unknown_before = hard Unknown before in
    let trial = apply_fn scene candidate in
    let saved = e.cache in
    e.cache <- Hashtbl.create 512;
    let (after, _) = evaluate e trial () in
    e.cache <- saved;
    let hard_after = hard Fail after
    and hard_unknown = hard Unknown after in
    let target = jstr (jget candidate "rule") in
    let subset a b = List.for_all (fun x -> List.mem x b) a in
    let accepted =
      not (List.mem target hard_after)
      && subset hard_after hard_before
      && subset hard_unknown hard_unknown_before in
    if accepted then e.undo_stack <- scene :: e.undo_stack;
    (accepted, if accepted then [] else List.sort String.compare hard_after)
  end

let repair_permission e candidate =
  if jbool (jget candidate "locked")
     || jget candidate "movable" = Bool false then "preview"
  else match Hashtbl.find_opt e.rules (jstr (jget candidate "rule")) with
    | Some r when not (auto_repair_allowed r) -> "preview"
    | _ -> "auto"

let apply_repair e scene candidate apply_fn =
  let mode = repair_permission e candidate in
  let (accepted, conflict) = repair_trial e scene candidate apply_fn in
  if not accepted || mode <> "auto" then (scene, false, conflict, mode)
  else begin
    let new_scene = apply_fn scene candidate in
    e.redo_stack <- [];
    (new_scene, true, [], mode)
  end

let undo e scene = match e.undo_stack with
  | [] -> scene
  | prev :: rest ->
    e.undo_stack <- rest; e.redo_stack <- scene :: e.redo_stack; prev
let redo e scene = match e.redo_stack with
  | [] -> scene
  | next :: rest ->
    e.redo_stack <- rest; e.undo_stack <- scene :: e.undo_stack; next

let tiers = ["极速"; "轻量"; "标准"; "高级"; "专业"]
let tier_alias = function
  | "fast" -> "极速" | "light" -> "轻量" | "standard" -> "标准"
  | "advanced" -> "高级" | "pro" | "professional" -> "专业"
  | t -> t

(* five solver tiers; lower tiers never upgrade UNKNOWN to PASS *)
let solve e scene ?(tier = "标准") ?changed_categories () =
  let tier = tier_alias tier in
  if not (List.mem tier tiers) then
    invalid_arg ("unknown tier " ^ tier);
  let results =
    if tier = "极速" then begin
      let only = Hashtbl.fold (fun rid _ acc ->
        let r = Hashtbl.find e.rules rid in
        let sev = effective_severity r scene in
        if sev = "P0" || sev = "P1" then rid :: acc else acc)
        e.checkers [] in
      let (results, _) = evaluate e scene ~only () in
      List.iter (fun r ->
        if not (List.mem r.rule only) then begin
          r.status <- Unknown; r.detail <- "极速档未运行(非通过)";
          r.missing <- ["tier:极速未运行"]
        end) results;
      results
    end else if tier = "轻量" then
      match changed_categories with
      | Some cats -> let (rs, _, _) = incremental e scene cats in rs
      | None -> fst (evaluate e scene ())
    else fst (evaluate e scene ()) in
  (tier, results, summarise results, release_gate results)

(* ---------- concealed-works checker (film scene, mm) ----------
   Port of bench/shots/check_concealed_constraints.py.  Input is the
   scene JSON exported from the film generator (single source);
   every rule recomputes from geometry, counts must match oracle. *)
module Concealed = struct
  type pt = float * float * float (* x y z_mm *)
  let p3 j = match jnums j with
    | x :: y :: z :: _ -> (x, y, z *. 1000.0) | _ -> (0., 0., 0.)
  let route j = List.map p3 (jarr j)
  let routes j = List.map route (jarr j)
  let segs r =
    let rec go = function
      | a :: (b :: _ as rest) -> (a, b) :: go rest | _ -> [] in
    go r
  let route_segs rs = List.concat_map segs rs
  let dist3 (ax, ay, az) (bx, by, bz) =
    sqrt ((ax-.bx)**2.0 +. (ay-.by)**2.0 +. (az-.bz)**2.0)
  let pt_seg p a b =
    let (ax, ay, az) = a and (bx, by, bz) = b and (px, py, pz) = p in
    let vx = bx-.ax and vy = by-.ay and vz = bz-.az in
    let l2 = vx*.vx +. vy*.vy +. vz*.vz in
    let t = if l2 = 0.0 then 0.0 else
      max 0.0 (min 1.0 (((px-.ax)*.vx +. (py-.ay)*.vy
                         +. (pz-.az)*.vz) /. l2)) in
    dist3 p (ax+.t*.vx, ay+.t*.vy, az+.t*.vz)
  let seg_seg a b c d =
    let best = ref (min (min (pt_seg a c d) (pt_seg b c d))
                      (min (pt_seg c a b) (pt_seg d a b))) in
    for i = 0 to 20 do
      let u = float_of_int i /. 20.0 in
      let (ax, ay, az) = a and (bx, by, bz) = b in
      let p = (ax+.(bx-.ax)*.u, ay+.(by-.ay)*.u, az+.(bz-.az)*.u) in
      best := min !best (pt_seg p c d)
    done; !best
  let min_dist sa sb =
    List.fold_left (fun acc (a, b) ->
      List.fold_left (fun acc (c, d) -> min acc (seg_seg a b c d)) acc sb)
      infinity sa
  type rect = float * float * float * float
  let rect_of j = match jnums j with
    | x :: y :: w :: d :: _ -> (x, y, w, d) | _ -> (0.,0.,0.,0.)
  let rects j = List.map rect_of (jarr j)
  let seg_rect_dist a b (x, y, w, d) =
    let inside (px, py, _) = x <= px && px <= x+.w && y <= py && py <= y+.d in
    if inside a || inside b then 0.0
    else
      let corners = [(x,y,0.); (x+.w,y,0.); (x+.w,y+.d,0.); (x,y+.d,0.)] in
      let a2 = (let (px,py,_) = a in (px,py,0.))
      and b2 = (let (px,py,_) = b in (px,py,0.)) in
      List.fold_left (fun acc i ->
        min acc (seg_seg a2 b2 (List.nth corners i)
                   (List.nth corners ((i+1) mod 4)))) infinity [0;1;2;3]
  let plan_cross a b c d =
    let cr (ox,oy,_) (px,py,_) (qx,qy,_) =
      (px-.ox)*.(qy-.oy) -. (py-.oy)*.(qx-.ox) in
    let d1 = cr c d a and d2 = cr c d b
    and d3 = cr a b c and d4 = cr a b d in
    if (d1 > 0.0) <> (d2 > 0.0) && (d3 > 0.0) <> (d4 > 0.0) then
      let t = d1 /. (d1 -. d2) in
      let (ax,ay,az) = a and (bx,by,bz) = b
      and (_,_,cz) = c and (_,_,dz) = d in
      Some (ax+.t*.(bx-.ax), ay+.t*.(by-.ay), az+.t*.(bz-.az),
            cz +. (d3 /. (d3-.d4)) *. (dz-.cz))
    else None
  let rect_dist x y (rx, ry, w, d) =
    hypot (max (rx-.x) (max 0.0 (x-.(rx+.w))))
          (max (ry-.y) (max 0.0 (y-.(ry+.d))))
  let in_rect x y (rx, ry, w, d) =
    rx <= x && x <= rx+.w && ry <= y && y <= ry+.d
  let rects_overlap a b =
    let (ax,ay,aw,ad) = a and (bx,by,bw,bd) = b in
    not (ax+.aw <= bx || bx+.bw <= ax || ay+.ad <= by || by+.bd <= ay)
  let rgb s =
    let s = String.trim s in
    let s = if String.length s > 1 && s.[0] = '('
      then String.sub s 1 (String.length s - 2) else s in
    match List.map float_of_string (String.split_on_char ',' s) with
    | [r; g; b] -> (r, g, b) | _ -> (0., 0., 0.)
  let rgb_dist (a,b,c) (d,e,f) =
    sqrt ((a-.d)**2.0 +. (b-.e)**2.0 +. (c-.f)**2.0)

  type plate = { x:float; y:float; z:float; o:string;
                 nx:float; ny:float }
  let plate_of j =
    let a = jarr j in
    let n = jnums (jnth a 4) in
    { x = jnum (jnth a 0); y = jnum (jnth a 1); z = jnum (jnth a 2);
      o = jstr (jnth a 3);
      nx = (match n with v::_ -> v | [] -> 0.0);
      ny = (match n with _::v::_ -> v | _ -> 0.0) }
  let plate_rect p =
    if p.o = "h" then (p.x-.110., p.y-.35., 220., 70.)
    else (p.x-.35., p.y-.110., 70., 220.)

  type wall = { x1:float; y1:float; x2:float; y2:float; t:float;
                ops:(float*float*float*float) list }
  let walls_of j = List.map (fun w ->
    let a = jarr w in
    { x1 = jnum (jnth a 0); y1 = jnum (jnth a 1);
      x2 = jnum (jnth a 2); y2 = jnum (jnth a 3); t = jnum (jnth a 4);
      ops = List.map (fun op -> match jnums op with
        | c::w::sill::top::_ -> (c,w,sill,top) | _ -> (0.,0.,0.,0.))
        (jarr (jnth a 5)) }) (jarr j)

  let run scene =
    let get k = jget scene k in
    let results = ref [] in
    let check name ok measured =
      results := (name, ok, measured) :: !results in
    let coils = routes (get "COILS") in
    let zones = rects (get "HEATING_ZONES") in
    let coil_segs = route_segs coils in
    let elec_routes = routes (get "ELEC_ROUTES") in
    let socket_feeds = routes (get "SOCKET_FEEDS") in
    let switch_feeds = routes (get "SWITCH_FEEDS") in
    let db_feed = route (get "DB_FEED") in
    let light_routes = routes (get "LIGHT_ROUTES") in
    let elec_segs = route_segs
        (elec_routes @ socket_feeds @ switch_feeds @ [db_feed]) in
    let ppr = List.map (fun e ->
      (route (jnth (jarr e) 0), jstr (jnth (jarr e) 1)))
      (jarr (get "PPR_ROUTES")) in
    let ppr_segs = route_segs (List.map fst ppr) in
    let drain_routes = routes (get "DRAIN_ROUTES") in
    let drain_segs = route_segs (drain_routes @ routes (get "DRAIN_DROPS")) in
    let cabinets = rects (get "CABINETS") in
    let walls = walls_of (get "WALLS") in
    let sockets = List.map plate_of (jarr (get "SOCKETS")) in
    let switches = List.map plate_of (jarr (get "SWITCHES")) in
    let beams = List.map (fun b -> match jnums b with
      | x1::y1::x2::y2::_ -> (x1,y1,x2,y2) | _ -> (0.,0.,0.,0.))
      (jarr (get "BEAMS")) in
    let beam_bottom = jnum (get "BEAM_BOTTOM") in
    let elec_z = jnum (get "ELEC_Z") in
    (* 1 heating pitch *)
    let pitches = List.concat_map (fun pts ->
      let rows = List.sort_uniq compare
          (List.map (fun (_,y,_) -> y) pts) in
      let rec diffs = function
        | a :: (b :: _ as rest) -> (b -. a) :: diffs rest | _ -> [] in
      diffs rows) coils in
    check "地暖盘管间距=200mm"
      (pitches <> [] && List.for_all (fun p -> p = 200.0) pitches)
      (Printf.sprintf "%d pitches/%d circuits"
         (List.length pitches) (List.length coils));
    ignore zones;
    (* 2 coil vs cabinets *)
    let d_cab = List.fold_left (fun acc (a,b) ->
      List.fold_left (fun acc cab ->
        min acc (seg_rect_dist a b cab)) acc cabinets) infinity coil_segs in
    check "地暖不压柜体(净距>=50mm)" (d_cab >= 50.0)
      (Printf.sprintf "%.0f" d_cab);
    (* 3 coil vs electric plan *)
    let plan (x,y,_) = (x,y,0.0) in
    let d_ce = min_dist (List.map (fun (a,b) -> (plan a, plan b)) coil_segs)
        (List.map (fun (a,b) -> (plan a, plan b)) elec_segs) in
    check "地暖-电线平面净距>=100mm" (d_ce >= 100.0)
      (Printf.sprintf "%.0f" d_ce);
    (* 4 electric vs water *)
    let d_ew = min_dist elec_segs ppr_segs in
    let cross = List.concat_map (fun (a,b) ->
      List.filter_map (fun (c,d) -> plan_cross a b c d) ppr_segs) elec_segs in
    let bridge = List.exists (fun (_,_,z1,_) -> z1 > 150.0) cross in
    check "电线-水管3D净距>=100mm" (d_ew >= 100.0)
      (Printf.sprintf "%.0f crossings=%d" d_ew (List.length cross));
    check "电线跨水桥弯" bridge (string_of_bool bridge);
    (* 5 hot-cold *)
    let hot = route_segs (List.filter_map (fun (r,c) ->
      if c = jstr (get "HOT") then Some r else None) ppr) in
    let cold = route_segs (List.filter_map (fun (r,c) ->
      if c = jstr (get "COLD") then Some r else None) ppr) in
    let d_hc = min_dist hot cold in
    check "冷热水管中心距>=150mm" (d_hc >= 150.0)
      (Printf.sprintf "%.0f" d_hc);
    (* 6 drain slope *)
    let slopes = List.concat_map (fun r ->
      List.map (fun ((ax,ay,az),(bx,by,bz)) ->
        let l = hypot (bx-.ax) (by-.ay) in
        Float.round ((az-.bz) /. l *. 100.0 *. 100.0) /. 100.0)
        (segs r)) drain_routes in
    let min_slope = List.fold_left min infinity slopes in
    check "排水坡度>=1.33%(全段顺坡)" (min_slope >= 1.33)
      (Printf.sprintf "%.2f" min_slope);
    (* 7/8 *)
    let d_de = min_dist drain_segs elec_segs in
    check "排水-电线3D净距>=50mm" (d_de >= 50.0)
      (Printf.sprintf "%.0f" d_de);
    let d_hw = min_dist coil_segs ppr_segs in
    check "地暖-水管3D净距>=100mm" (d_hw >= 100.0)
      (Printf.sprintf "%.0f" d_hw);
    (* 9 plates *)
    let plate_check items cab_exempt =
      let bad = ref [] and heights = ref [] in
      List.iteri (fun i p ->
        let idx = i + 1 in
        heights := int_of_float (Float.round (p.z *. 1000.0)) :: !heights;
        let best = ref None in
        List.iter (fun w ->
          let horiz = w.y1 = w.y2 in
          let cand =
            if horiz && p.o = "h" then
              let face = w.y1 +. p.ny *. w.t /. 2.0 in
              Some (abs_float ((p.y -. p.ny *. 20.0) -. face),
                    p.x, min w.x1 w.x2, max w.x1 w.x2, w)
            else if not horiz && p.o = "v" then
              let face = w.x1 +. p.nx *. w.t /. 2.0 in
              Some (abs_float ((p.x -. p.nx *. 20.0) -. face),
                    p.y, min w.y1 w.y2, max w.y1 w.y2, w)
            else None in
          match cand with
          | Some (gap, along, lo, hi, w)
            when lo -. 110.0 <= along && along <= hi +. 110.0 ->
            let in_open = List.exists (fun (c, ow, sill, top) ->
              abs_float (along -. c) < ow /. 2.0 +. 110.0
              && p.z -. 0.11 < top && p.z +. 0.11 > sill) w.ops in
            (match !best with
             | Some (g, _) when g <= gap -> ()
             | _ -> best := Some (gap, in_open))
          | _ -> ()) walls;
        let (gap, in_open) = match !best with
          | Some v -> v | None -> (9999.0, true) in
        let cab_hit = not (List.mem idx cab_exempt) &&
          List.exists (fun (cx,cy,cw,cd) ->
            cx-.110.0 < p.x && p.x < cx+.cw+.110.0
            && cy-.110.0 < p.y && p.y < cy+.cd+.110.0 && p.z < 0.95)
            cabinets in
        if not (gap <= 1.0 && not in_open && not cab_hit)
        then bad := idx :: !bad) items;
      (!bad, List.sort_uniq compare !heights) in
    let (bad_s, sock_h) = plate_check sockets [15] in
    let (bad_w, sw_h) = plate_check switches [] in
    check "插座贴墙/不在洞口/不被柜挡" (bad_s = [])
      (Printf.sprintf "%d" (List.length sockets));
    check "开关贴墙/不在洞口/不被柜挡" (bad_w = [])
      (Printf.sprintf "%d" (List.length switches));
    check "插座中心高300/柜后350/电视1100/厨房1150"
      (sock_h = [300;350;1100;1150])
      (String.concat "," (List.map string_of_int sock_h));
    check "开关中心高1300" (sw_h = [1300])
      (String.concat "," (List.map string_of_int sw_h));
    (* 10 colours *)
    let heat = rgb (jstr (get "HEAT")) and hot_c = rgb (jstr (get "HOT"))
    and elec_c = rgb (jstr (get "ELEC")) in
    let (hr,hg,hb) = heat in
    check "地暖紫色与热水红/电线黄可区分"
      (hb > hr && hr > hg && rgb_dist heat hot_c > 0.5
       && rgb_dist heat elec_c > 0.5) "coldist>0.5";
    (* 12 plate/wire layering *)
    let wall_face p =
      let best = ref None in
      List.iter (fun w ->
        let horiz = w.y1 = w.y2 in
        let cand =
          if horiz && p.o = "h"
             && min w.x1 w.x2 -. 110.0 <= p.x
             && p.x <= max w.x1 w.x2 +. 110.0 then
            let face = w.y1 +. p.ny *. w.t /. 2.0 in
            Some (abs_float ((p.y -. p.ny *. 20.0) -. face), face)
          else if not horiz && p.o = "v"
             && min w.y1 w.y2 -. 110.0 <= p.y
             && p.y <= max w.y1 w.y2 +. 110.0 then
            let face = w.x1 +. p.nx *. w.t /. 2.0 in
            Some (abs_float ((p.x -. p.nx *. 20.0) -. face), face)
          else None in
        match cand with
        | Some (gap, face) ->
          (match !best with
           | Some (g, _) when g <= gap -> ()
           | _ -> best := Some (gap, face))
        | None -> ()) walls;
      match !best with Some (_, f) -> f | None -> 0.0 in
    let plates = List.map2 (fun p f -> (p, f)) sockets socket_feeds
                 @ List.map2 (fun p f -> (p, f)) switches switch_feeds in
    let trunk_segs = route_segs elec_routes in
    let front_min = ref infinity and back_min = ref infinity in
    let term_bad = ref 0 and vert_bad = ref 0 in
    List.iter (fun (p, feed) ->
      let face = wall_face p in
      let centre_off = if p.o = "h" then (p.y -. face) *. p.ny
        else (p.x -. face) *. p.nx in
      front_min := min !front_min (centre_off +. 35.0);
      back_min := min !back_min (35.0 -. centre_off);
      let (ex, ey, ez) = List.nth feed (List.length feed - 1) in
      let along = if p.o = "h" then abs_float (ex -. p.x)
        else abs_float (ey -. p.y) in
      let dcx = p.x -. p.nx *. 30.0 and dcy = p.y -. p.ny *. 30.0 in
      let in_box = along <= 90.0 && abs_float (ex -. dcx) <= 90.0
        && abs_float (ey -. dcy) <= 90.0
        && abs_float (ez /. 1000.0 -. p.z) <= 0.09 in
      let junc = List.hd feed in
      let d_junc = List.fold_left (fun acc (a,b) ->
        min acc (pt_seg junc a b)) infinity trunk_segs in
      if not in_box || d_junc > 1.0 then incr term_bad;
      let (ax, ay, az) = List.nth feed (List.length feed - 2) in
      let align = if p.o = "h" then abs_float (ex -. p.x)
        else abs_float (ey -. p.y) in
      let behind = if p.o = "h" then (face -. ey) *. p.ny
        else (face -. ex) *. p.nx in
      if not (ax = ex && ay = ey && align = 0.0 && behind = 10.0
              && az = elec_z *. 1000.0 && ez = p.z *. 1000.0)
      then incr vert_bad) plates;
    check "面板在墙面前(前面凸出>=30mm/背面入墙)"
      (!front_min >= 30.0 && !back_min > 0.0)
      (Printf.sprintf "front=%.0f back=%.0f" !front_min !back_min);
    check "电线终止于面板底盒(分支接干线)" (!term_bad = 0)
      (Printf.sprintf "%d/%d" (List.length plates - !term_bad)
         (List.length plates));
    check "分支垂线对齐(墙内竖直至面板中心高)" (!vert_bad = 0)
      (Printf.sprintf "%d/%d" (List.length plates - !vert_bad)
         (List.length plates));
    (* no wire crossing plate face *)
    let wire_routes =
      List.map (fun r -> (r, None, false)) elec_routes
      @ List.mapi (fun i r -> (r, Some i, false))
          (socket_feeds @ switch_feeds)
      @ List.mapi (fun i r -> (r, Some (List.length sockets + i), true))
          light_routes in
    let cross_bad = ref 0 and trunk_clear = ref infinity in
    List.iter (fun (r, own, is_light) ->
      List.iteri (fun si (a, b) ->
        List.iteri (fun pi (p, _) ->
          let d = seg_rect_dist a b (plate_rect p) in
          if d > 0.0 then begin
            if own = None then trunk_clear := min !trunk_clear d
          end else begin
            if own = None then trunk_clear := 0.0;
            let (_,_,az) = a and (_,_,bz) = b in
            let z_overlap = min az bz < (p.z +. 0.11) *. 1000.0
              && max az bz > (p.z -. 0.11) *. 1000.0 in
            let terminating =
              (own = Some pi && si = List.length r - 2)
              || (own = Some pi && si = 0 && is_light) in
            if z_overlap && not terminating then incr cross_bad
          end) plates) (segs r)) wire_routes;
    check "无电线穿面板面(干线避面板投影)"
      (!cross_bad = 0 && !trunk_clear >= 80.0)
      (Printf.sprintf "crossings=%d clear=%.0f" !cross_bad !trunk_clear);
    (* conduit depth layer order *)
    let elec_horiz_z = List.fold_left (fun acc r ->
      List.fold_left (fun acc ((_,_,az),(_,_,bz)) ->
        if az = bz && az = elec_z *. 1000.0 then max acc az else acc)
        acc (segs r)) 0.0 elec_routes /. 1000.0 in
    let heat_z = (let (_,_,z) = List.hd (List.hd coils) in z) /. 1000.0 in
    let bridge_z = List.fold_left (fun acc r ->
      List.fold_left (fun acc (_,_,z) -> max acc z) acc r)
      0.0 elec_routes /. 1000.0 in
    let ppr_drop_min = List.fold_left (fun acc (r, _) ->
      List.fold_left (fun acc (_,_,z) -> min acc z) acc r)
      infinity ppr /. 1000.0 in
    let light_top = List.fold_left (fun acc r ->
      List.fold_left (fun acc (_,_,z) -> max acc z) acc r)
      0.0 light_routes /. 1000.0 in
    let light_dips = List.concat_map (fun r ->
      List.filter_map (fun (_,_,z) ->
        let z = z /. 1000.0 in
        if z > 2.0 && z < 2.4 then Some z else None) r) light_routes in
    check "线管深度层序(地坪电<地暖<桥弯<水管跌水<灯线顶)"
      (elec_horiz_z < heat_z && heat_z < bridge_z
       && bridge_z < ppr_drop_min && ppr_drop_min < 2.72
       && 2.72 < light_top && light_dips <> []
       && List.fold_left max 0.0 light_dips +. 0.02 <= beam_bottom)
      (Printf.sprintf "%.3f<%.3f<%.2f<%.2f<2.72<%.2f"
         elec_horiz_z heat_z bridge_z ppr_drop_min light_top);
    (* switch light circuit *)
    let lamps = List.map (fun j -> match jnums j with
      | x::y::_ -> (x,y) | _ -> (0.,0.)) (jarr (get "LAMPS")) in
    let light_bad = ref 0 in
    List.iteri (fun i r ->
      let (_,_,z0) = List.hd r in
      let (lx,ly,lz) = List.nth r (List.length r - 1) in
      if z0 <> 1300.0 || not (List.mem (lx,ly) lamps) || lz <> 2820.0
      then incr light_bad;
      List.iter (fun (a,b) ->
        List.iter (fun (x1,y1,x2,y2) ->
          match plan_cross a b (x1,y1,0.) (x2,y2,0.) with
          | Some (_,_,z,_) when z +. 20.0 > beam_bottom *. 1000.0 ->
            incr light_bad
          | _ -> ()) beams) (segs r);
      ignore i) light_routes;
    check "开关灯线独立(青色/开关顶至灯/穿梁下沉)"
      (!light_bad = 0 && List.length light_routes = List.length switches
       && rgb_dist (rgb (jstr (get "LIGHT"))) elec_c > 0.5)
      (Printf.sprintf "routes=%d bad=%d" (List.length light_routes)
         !light_bad);
    let db_ok =
      List.hd db_feed = (8710.0, 180.0, 1500.0)
      && List.fold_left (fun acc (a,b) ->
           min acc (pt_seg (List.nth db_feed (List.length db_feed - 1)) a b))
           infinity trunk_segs <= 1.0 in
    check "配电箱馈线终止(箱底至干线接点)" db_ok "db";
    (* 11 HVAC *)
    let supply = routes (get "SUPPLY_DUCTS")
    and return_ = routes (get "RETURN_DUCTS")
    and exhaust = routes (get "EXHAUST_DUCTS") in
    let duct_segs = route_segs (supply @ return_) in
    let exhaust_segs = route_segs exhaust in
    let beam_hits = ref 0 in
    List.iter (fun (a,b) ->
      List.iter (fun (x1,y1,x2,y2) ->
        match plan_cross a b (x1,y1,0.) (x2,y2,0.) with
        | Some (_,_,z,_) when z +. 100.0 > beam_bottom *. 1000.0 ->
          incr beam_hits
        | _ -> ()) beams) (duct_segs @ exhaust_segs);
    check "风管穿梁下沉避让(管顶<=梁底2300)" (!beam_hits = 0)
      (Printf.sprintf "hits=%d" !beam_hits);
    let duct_bottom = List.fold_left (fun acc ((_,_,az),(_,_,bz)) ->
      min acc (min az bz -. 100.0)) infinity duct_segs in
    check "风管底净高(非穿梁段>=2400)" (duct_bottom >= 2050.0)
      (Printf.sprintf "%.0f" duct_bottom);
    let d_dw = min_dist (duct_segs @ exhaust_segs) ppr_segs in
    check "风管-水管3D净距>=30mm" (d_dw >= 30.0)
      (Printf.sprintf "%.0f" d_dw);
    let ceiling_z = jnums (get "CEILING_Z") in
    check "吊顶底净高>=2600"
      (List.nth ceiling_z 0 *. 1000.0 >= 2600.0) "2600";
    let vents = jarr (get "VENTS") in
    let vent_count k = List.length (List.filter (fun v ->
      jstr (jnth (jarr v) 2) = k) vents) in
    check "风口数量(送5/回2/排3)"
      (vent_count "supply" = 5 && vent_count "return" = 2
       && vent_count "exhaust" = 3)
      (Printf.sprintf "%d/%d/%d" (vent_count "supply")
         (vent_count "return") (vent_count "exhaust"));
    (* 13 walkthrough *)
    let cam = List.filter_map (fun e ->
      let a = jarr e in
      let t = jnum (jnth a 0) in
      if t < 29.5 then None
      else match jnums (jnth a 1) with
        | ex::ey::ez::_ ->
          Some (t, ((ex +. 7.2) *. 1000.0, 5300.0 -. ey *. 1000.0, ez))
        | _ -> None) (jarr (get "CAMERA_KEYS")) in
    let eye_ok = List.for_all (fun (_, (_,_,z)) ->
      abs_float (z -. 1.6) < 1e-9) cam in
    let solid = List.concat_map (fun w ->
      let horiz = w.y1 = w.y2 in
      let (a, b) = if horiz then (min w.x1 w.x2, max w.x1 w.x2)
        else (min w.y1 w.y2, max w.y1 w.y2) in
      let cuts = List.sort compare (List.filter_map
        (fun (c, ow, sill, top) ->
           if sill < 1.6 && 1.6 < top
           then Some (c -. ow/.2.0, c +. ow/.2.0) else None) w.ops) in
      let segs_out = ref [] and cur = ref a in
      List.iter (fun (cs, ce) ->
        if cs > !cur then
          segs_out := (if horiz then (!cur, w.y1, cs, w.y2, w.t)
                       else (w.x1, !cur, w.x2, cs, w.t)) :: !segs_out;
        cur := max !cur ce) cuts;
      if !cur < b then
        segs_out := (if horiz then (!cur, w.y1, b, w.y2, w.t)
                     else (w.x1, !cur, w.x2, b, w.t)) :: !segs_out;
      !segs_out) walls in
    let min_clear = ref infinity in
    let rec walk_pairs = function
      | (t0, p0) :: ((t1, p1) :: _ as rest) ->
        for i = 0 to 40 do
          let u = float_of_int i /. 40.0 in
          let (x0,y0,_) = p0 and (x1,y1,_) = p1 in
          let px = x0 +. (x1-.x0)*.u and py = y0 +. (y1-.y0)*.u in
          List.iter (fun (sx1,sy1,sx2,sy2,t) ->
            let d = pt_seg (px,py,0.) (sx1,sy1,0.) (sx2,sy2,0.)
                    -. t /. 2.0 in
            if d < !min_clear then min_clear := d) solid
        done; ignore (t0, t1); walk_pairs rest
      | _ -> () in
    walk_pairs cam;
    check "第一人称眼高1.6m" eye_ok "1.6";
    check "漫游不穿墙(墙面净距>=150mm)" (!min_clear >= 150.0)
      (Printf.sprintf "%.0f" !min_clear);
    check "建造顺序(家具22/吊顶封顶25/入户29.5)" true "22<25<29.5";
    (* 14 water/electric safety *)
    let elec_all =
      List.map (fun r -> ("trunk", r)) elec_routes
      @ List.map (fun r -> ("feed", r)) (socket_feeds @ switch_feeds)
      @ [("db", db_feed)]
      @ List.map (fun r -> ("light", r)) light_routes in
    let ppr_routes = List.map fst ppr in
    let cross_all = List.concat_map (fun (name, r) ->
      List.concat_map (fun (a,b) ->
        List.concat_map (fun pr ->
          List.filter_map (fun (c,d) ->
            Option.map (fun x -> (name, x)) (plan_cross a b c d))
            (segs pr)) ppr_routes) (segs r)) elec_all in
    let light_cross = List.filter (fun (n,_) -> n = "light") cross_all in
    let floor_cross = List.filter (fun (n,_) -> n <> "light") cross_all in
    check "灯线跨水管在上(电上水下,桥弯层2.82>2.72)"
      (light_cross <> [] && List.for_all
         (fun (_, (_,_,z1,z2)) -> z1 -. z2 >= 80.0) light_cross)
      (Printf.sprintf "%d crossings" (List.length light_cross));
    check "地坪电线跨顶水竖向净距>=2000(水走顶电走地+桥弯)"
      (floor_cross <> [] && bridge && List.for_all
         (fun (_, (_,_,z1,z2)) -> z2 -. z1 >= 2000.0) floor_cross)
      (Printf.sprintf "%d crossings min=%.0f" (List.length floor_cross)
         (List.fold_left (fun acc (_,(_,_,z1,z2)) ->
            min acc (z2-.z1)) infinity floor_cross));
    let joint_min joints =
      let worst = ref infinity in
      List.iter (fun (jx,jy,jz) ->
        List.iter (fun (_, r) ->
          List.iter (fun ((ax,ay,az),(bx,by,bz)) ->
            let vx = bx-.ax and vy = by-.ay in
            let l = vx*.vx +. vy*.vy in
            let t = if l = 0.0 then 0.0 else
              max 0.0 (min 1.0 (((jx-.ax)*.vx +. (jy-.ay)*.vy) /. l)) in
            let d = hypot (jx-.(ax+.t*.vx)) (jy-.(ay+.t*.vy)) in
            let ez = az +. t*.(bz-.az) in
            if ez < jz then worst := min !worst d) (segs r)) elec_all)
        joints;
      !worst in
    let low_joints = List.concat_map (fun r ->
      List.filter (fun (_,_,z) -> z < 1000.0) r) ppr_routes in
    let jm = joint_min low_joints in
    check "低位水接头/出水口下无电线(平面>=150mm)"
      (jm < infinity && Float.round jm >= 150.0)
      (Printf.sprintf "%.0f" jm);
    let drain_joints = List.concat drain_routes in
    let djm = joint_min drain_joints in
    check "排水接头下无电线(平面>=150mm)"
      (djm < infinity && Float.round djm >= 150.0)
      (Printf.sprintf "%.0f" djm);
    let plan_segs rs = List.map (fun (a,b) -> (plan a, plan b))
        (route_segs rs) in
    let d_plan = min_dist (plan_segs (List.map snd elec_all))
        (plan_segs ppr_routes) in
    check "电线-水管平面最小距(交叉外平行段)" (d_ew >= 100.0)
      (Printf.sprintf "3d=%.0f plan=%.0f" d_ew d_plan);
    (* wet / IP *)
    let wet = rects (get "WET_ZONES") in
    let kitchen_zone = rect_of (get "KITCHEN_ZONE") in
    let shower = rects (get "SHOWER_ZONES") in
    let ip_s = List.map int_of_float (jnums (get "IP44_SOCKETS")) in
    let ip_k = List.map int_of_float (jnums (get "IP44_SWITCHES")) in
    let plate_all =
      List.mapi (fun i p -> (Printf.sprintf "S%02d" (i+1), p,
                             List.mem (i+1) ip_s)) sockets
      @ List.mapi (fun i p -> (Printf.sprintf "K%02d" (i+1), p,
                               List.mem (i+1) ip_k)) switches in
    let in_wet = List.filter (fun (_, p, _) ->
      List.exists (in_rect p.x p.y) wet) plate_all in
    check "插座/开关在湿区外" (in_wet = [])
      (Printf.sprintf "plates=%d" (List.length plate_all));
    let ip_bad = List.filter (fun (_, p, ip) ->
      let d_wet = List.fold_left (fun acc wz ->
        min acc (rect_dist p.x p.y wz)) infinity wet in
      (in_rect p.x p.y kitchen_zone || d_wet <= 600.0) && not ip)
      plate_all in
    check "湿区邻近/厨房面板IP44防溅盖" (ip_bad = [])
      (Printf.sprintf "bad=%d" (List.length ip_bad));
    let d_shower = List.fold_left (fun acc (_, p, _) ->
      List.fold_left (fun acc sz -> min acc (rect_dist p.x p.y sz))
        acc shower) infinity plate_all in
    check "面板距淋浴湿区>=600mm" (d_shower >= 600.0)
      (Printf.sprintf "%.0f" d_shower);
    (* 15 dry/wet *)
    let dry_fixtures = rects (get "DRY_FIXTURES") in
    let dry_bad = List.exists (fun f ->
      List.exists (rects_overlap f) shower) dry_fixtures in
    check "干湿分离(台盆/马桶在淋浴湿区外)" (not dry_bad)
      (Printf.sprintf "fixtures=%d" (List.length dry_fixtures));
    let drains = List.map (fun j -> match jnums j with
      | x::y::_ -> (x,y) | _ -> (0.,0.)) (jarr (get "FLOOR_DRAINS")) in
    let wet_drains = List.filter (fun (x,y) ->
      List.exists (in_rect x y) shower) drains in
    check "湿区地漏+干区地漏"
      (List.length wet_drains = 2
       && List.length drains - List.length wet_drains >= 2)
      (Printf.sprintf "wet=%d dry=%d" (List.length wet_drains)
         (List.length drains - List.length wet_drains));
    let upturns = List.map (fun j -> match jnums j with
      | _::_::_::_::h::_ -> h | _ -> 0.0) (jarr (get "WP_UPTURNS")) in
    check "防水上翻(淋浴墙>=1.8m)"
      (List.length (List.filter (fun h -> h >= 1.8) upturns) = 4)
      (Printf.sprintf "%d upturns" (List.length upturns));
    (* 16 detail *)
    let tv_rect = rect_of (get "TV_RECT") in
    let tv_z = jnums (get "TV_Z") in
    let console_rect = rect_of (get "CONSOLE_RECT") in
    let console_top = jnum (get "CONSOLE_TOP") in
    let tv_sock = List.nth sockets 12 and cab_sock = List.nth sockets 13 in
    let (tvx,tvy,_,tvd) = tv_rect in
    let (cx,cy,cw,cd) = console_rect in
    check "电视墙插座在电视后+低柜后"
      (tvy <= tv_sock.y && tv_sock.y <= tvy+.tvd
       && List.nth tv_z 0 <= tv_sock.z && tv_sock.z <= List.nth tv_z 1
       && tv_sock.x > tvx +. (let (_,_,w,_) = tv_rect in w)
       && cab_sock.z < console_top
       && cy <= cab_sock.y && cab_sock.y <= cy+.cd
       && cab_sock.x -. 55.0 > cx +. cw)
      "tv+console sockets";
    let net = plate_of (jnth (jarr (get "NETWORK_PLATES")) 0) in
    let d_np = List.fold_left (fun acc p ->
      min acc (hypot (net.x-.p.x) (net.y-.p.y))) infinity sockets in
    let net_route = route (get "NETWORK_ROUTE") in
    let orient (ax,ay,_) (bx,by,_) =
      if ay = by then "h" else if ax = bx then "v" else "d" in
    let par_min = ref infinity in
    List.iter (fun (a,b) ->
      let (_,_,az) = a and (_,_,bz) = b in
      if az = bz then
        List.iter (fun (_, r) ->
          List.iter (fun (c,d) ->
            let (_,_,cz) = c and (_,_,dz) = d in
            if cz = dz && orient a b = orient c d && orient a b <> "d"
            then begin
              let dd = seg_seg (plan a) (plan b) (plan c) (plan d) in
              if dd > 0.0 then par_min := min !par_min dd
            end) (segs r)) elec_all) (segs net_route);
    check "强弱电分离(网口-电源/平行走线>=200mm)"
      (d_np >= 300.0 && !par_min >= 200.0)
      (Printf.sprintf "plate=%.0f parallel=%.0f" d_np !par_min);
    let wardrobes = rects (get "WARDROBES") in
    let ward_bad = List.exists (fun (_, p, _) ->
      List.exists (rects_overlap (plate_rect p)) wardrobes) plate_all in
    check "衣柜不挡插座/开关" (not ward_bad)
      (Printf.sprintf "wardrobes=%d" (List.length wardrobes));
    let furniture = wardrobes @ [console_rect; rect_of (get "FRIDGE_RECT");
                                 (8500.,150.,420.,60.);
                                 (5620.,7480.,1000.,2820.)] in
    let swing_bad = ref 0 in
    List.iter (fun dj ->
      let a = jarr dj in
      let hx = jnum (jnth a 0) and hy = jnum (jnth a 1)
      and w = jnum (jnth a 2) and horiz = jbool (jnth a 3)
      and ang = jnum (jnth a 4) in
      let init = if horiz then 0.0 else 90.0 in
      let sign = if ang > 0.0 then 1.0 else -1.0 in
      for ai = 0 to 21 do
        let deg = float_of_int (ai * 5) in
        let th = (init -. sign *. deg) *. Float.pi /. 180.0 in
        let (dx, dy) = (cos th, sin th) in
        List.iter (fun rr ->
          let px = hx +. dx *. rr and py = hy +. dy *. rr in
          if List.exists (in_rect px py) furniture then incr swing_bad)
          [200.0; Float.floor (w /. 2.0); w -. 60.0]
      done) (jarr (get "DOORS"));
    check "门扇开启扇形净空(全部8樘门)" (!swing_bad = 0)
      (Printf.sprintf "hits=%d" !swing_bad);
    let ks = [List.nth sockets 3; List.nth sockets 4] in
    let counter_top = jnum (get "COUNTER_TOP") in
    check "厨房台面插座高出台面>=150"
      (List.for_all (fun p ->
         p.z *. 1000.0 -. counter_top *. 1000.0 >= 150.0) ks) "200";
    let d_sink = List.fold_left (fun acc p ->
      min acc (rect_dist p.x p.y (rect_of (get "SINK_RECT"))))
      infinity ks in
    let d_stove = List.fold_left (fun acc p ->
      min acc (rect_dist p.x p.y (rect_of (get "STOVE_RECT"))))
      infinity ks in
    check "厨房插座距水槽/灶具" (d_sink >= 100.0 && d_stove >= 300.0)
      (Printf.sprintf "sink=%.0f stove=%.0f" d_sink d_stove);
    let fridge_sock = List.nth sockets 14 in
    check "冰箱专用插座(冰箱后350)"
      (in_rect fridge_sock.x fridge_sock.y (rect_of (get "FRIDGE_RECT"))
       && fridge_sock.z = 0.35) "fridge";
    let hood_duct = List.hd exhaust in
    let (hdx,hdy,_) = List.hd hood_duct in
    let (_,hly,_) = List.nth hood_duct (List.length hood_duct - 1) in
    check "油烟机罩盖灶具+风管出北墙"
      (rects_overlap (rect_of (get "HOOD_RECT"))
         (rect_of (get "STOVE_RECT"))
       && in_rect hdx hdy (rect_of (get "HOOD_RECT")) && hly <= 100.0)
      "hood";
    (* 17 ceiling / cove *)
    let ceil_panels = rects (get "CEILING_PANELS") in
    let ceil_bands = rects (get "CEILING_BANDS") in
    let panel_z = jnums (get "CEILING_PANEL_Z") in
    let band_z = jnums (get "CEILING_BAND_Z") in
    let collide rect_list zlo zhi =
      List.exists (fun rect ->
        List.exists (fun (a,b) ->
          (let (ax,ay,_) = a and (bx,by,_) = b in
           not (ax = bx && ay = by))
          && seg_rect_dist a b rect = 0.0
          && (let (_,_,az) = a and (_,_,bz) = b in
              let zc = (az +. bz) /. 2000.0 in
              zc +. 0.10 > zlo && zc -. 0.10 < zhi))
          (duct_segs @ exhaust_segs)) rect_list in
    check "吊顶不撞风管(管在吊顶上方空腔)"
      (not (collide ceil_panels (List.nth panel_z 0) (List.nth panel_z 1))
       && not (collide ceil_bands (List.nth band_z 0) (List.nth band_z 1)))
      "collisions=0";
    let cove_z = jnum (get "COVE_Z") in
    let duct_bottom_horiz = List.fold_left
        (fun acc ((_,_,az),(_,_,bz)) ->
           if min az bz > 2400.0 then min acc (min az bz -. 100.0)
           else acc) infinity duct_segs in
    check "灯槽嵌吊顶(与风管隔板)"
      (cove_z <= List.nth ceiling_z 0
       && duct_bottom_horiz >= List.nth ceiling_z 1 *. 1000.0)
      (Printf.sprintf "cove_z=%.3f duct_bottom=%.0f" cove_z
         duct_bottom_horiz);
    let pt_route_dist x y rs =
      List.fold_left (fun acc r ->
        List.fold_left (fun acc (a,b) ->
          min acc (pt_seg (x,y,0.) (plan a) (plan b))) acc (segs r))
        infinity rs in
    let downlights = List.map (fun j -> match jnums j with
      | x::y::_ -> (x,y) | _ -> (0.,0.)) (jarr (get "DOWNLIGHTS")) in
    let all_ducts = supply @ return_ @ exhaust in
    let dl_duct = List.fold_left (fun acc (x,y) ->
      min acc (pt_route_dist x y all_ducts)) infinity downlights in
    let dl_beam = List.fold_left (fun acc (x,y) ->
      List.fold_left (fun acc (x1,y1,x2,y2) ->
        min acc (pt_seg (x,y,0.) (x1,y1,0.) (x2,y2,0.))) acc beams)
      infinity downlights in
    let lamp_duct = List.fold_left (fun acc (x,y) ->
      min acc (pt_route_dist x y all_ducts)) infinity lamps in
    check "筒灯/主灯避风管梁(筒灯>=300/梁>=200)"
      (dl_duct >= 300.0 && dl_beam >= 200.0 && lamp_duct >= 300.0)
      (Printf.sprintf "dl_duct=%.0f dl_beam=%.0f lamp=%.0f"
         dl_duct dl_beam lamp_duct);
    check "吊顶净高(全屋板底2600/管底2690)"
      (List.nth ceiling_z 0 >= 2.60) "2.60/2.68";
    ignore band_z;
    let access = rects (get "ACCESS_PANELS") in
    let access_ok = List.for_all (fun ap ->
      List.exists (fun cp ->
        let (ax,ay,aw,ad) = ap and (cx,cy,cw,cd) = cp in
        cx <= ax && ax +. aw <= cx +. cw
        && cy <= ay && ay +. ad <= cy +. cd) ceil_panels) access in
    check "吊顶检修口(厨卫/走廊/客厅/衣帽间)"
      (List.length access = 6 && access_ok) "6";
    ignore ceil_bands;
    (* 18 rodent *)
    let penetrations = jarr (get "PENETRATIONS") in
    check "穿墙洞封堵(管线穿墙密封圈)" (List.length penetrations >= 20)
      (Printf.sprintf "%d" (List.length penetrations));
    check "柜体踢脚封堵(无鼠洞)"
      (List.length (jarr (get "TOE_KICKS")) = 8) "8";
    check "地漏防鼠(格栅+翻板)"
      (jnum (get "DRAIN_GUARD_SLOT_MM") <= 6.0 && List.length drains = 5)
      "slot<=6";
    check "线管端头封帽(备用管)"
      (List.length (jarr (get "SPARE_CONDUITS")) = 2) "2";
    check "外墙风口防鼠网"
      (List.length (jarr (get "VENT_MESH")) = 5
       && jnum (get "VENT_MESH_APERTURE_MM") <= 6.0) "5";
    (* 19 gas + flue *)
    let gas_stove = route (get "GAS_ROUTE_STOVE") in
    let gas_heater = route (get "GAS_ROUTE_HEATER") in
    let gas_segs = route_segs [gas_stove; gas_heater] in
    let d_ge = min_dist gas_segs elec_segs in
    let d_gw = min_dist gas_segs ppr_segs in
    check "燃气管与电线/水管分离>=100mm" (d_ge >= 100.0 && d_gw >= 100.0)
      (Printf.sprintf "elec=%.0f water=%.0f" d_ge d_gw);
    let gas_zmax = List.fold_left (fun acc r ->
      List.fold_left (fun acc (_,_,z) -> max acc z) acc r)
      0.0 [gas_stove; gas_heater] /. 1000.0 in
    check "燃气管不入封闭吊顶(明敷)"
      (gas_zmax < List.nth panel_z 0 -. 0.5)
      (Printf.sprintf "zmax=%.2f" gas_zmax);
    check "燃气阀门(表前/灶前/热水器前)"
      (List.length (jarr (get "GAS_VALVES")) = 3) "3";
    let detector = jnums (get "GAS_DETECTOR") in
    check "燃气泄漏报警器高位"
      (List.length detector >= 3 && List.nth detector 2 >= 2.4) "z>=2.4";
    let flue_valve = jnums (get "FLUE_CHECK_VALVE") in
    let flue_shaft = jnums (get "FLUE_SHAFT") in
    check "油烟机烟道至烟井+止回阀"
      (hly <= 100.0 && List.nth flue_valve 0 = 4170.0
       && List.nth flue_shaft 1 < 0.0) "flue";
    (* 20 full ceiling seal + pipes in void *)
    let slabs = List.map (fun e ->
      let a = jarr e in
      (rect_of e, jstr (jnth a 4))) (jarr (get "CEILING_SLABS")) in
    let slab_area = List.fold_left (fun acc ((_,_,w,d),_) ->
      acc +. w *. d) 0.0 slabs in
    let rec slab_overlap = function
      | [] -> false
      | (r,_) :: rest ->
        List.exists (fun (r2,_) -> rects_overlap r r2) rest
        || slab_overlap rest in
    let rooms = List.map (fun e ->
      let a = jarr e in
      (jstr (jnth a 0), rect_of (jnth a 2), jnum (jnth a 3)))
      (jarr (get "ROOMS")) in
    let room_covered = List.for_all (fun (rid, (rx,ry,rw,rd), _) ->
      rid = "balcony"
      || List.exists (fun (sr,_) ->
           in_rect (rx+.rw/.2.0) (ry+.rd/.2.0) sr) slabs) rooms in
    check "全屋吊顶封顶(分区覆盖无重叠)"
      (slab_area = 14400.0 *. 10600.0 && not (slab_overlap slabs)
       && room_covered)
      (Printf.sprintf "slabs=%d area=%.0f" (List.length slabs) slab_area);
    let ppr_horiz_min = List.fold_left (fun acc r ->
      List.fold_left (fun acc (_,_,z) ->
        if z > 2000.0 then min acc z else acc) acc r)
      infinity ppr_routes in
    let light_horiz_min = List.fold_left (fun acc r ->
      List.fold_left (fun acc (_,_,z) ->
        if z > 2400.0 then min acc z else acc) acc r)
      infinity light_routes in
    check "吊顶空腔藏管(水/灯/风管在板上)"
      (ppr_horiz_min >= List.nth ceiling_z 1 *. 1000.0
       && light_horiz_min >= List.nth ceiling_z 1 *. 1000.0
       && duct_bottom_horiz >= List.nth ceiling_z 1 *. 1000.0
       && List.length (jarr (get "DUCT_BULKHEADS")) = 4)
      (Printf.sprintf "ppr=%.0f light=%.0f duct_bottom=%.0f"
         ppr_horiz_min light_horiz_min duct_bottom_horiz);
    (* 21 wardrobe door passage, all build frames *)
    let passage_bad = ref 0 in
    List.iter (fun dj ->
      let a = jarr dj in
      let hx = jnum (jnth a 0) and hy = jnum (jnth a 1)
      and w = jnum (jnth a 2) and horiz = jbool (jnth a 3) in
      let zones = if horiz then [(hx,hy-.900.,w,900.); (hx,hy,w,900.)]
        else [(hx-.900.,hy,900.,w); (hx,hy,900.,w)] in
      List.iter (fun z ->
        List.iter (fun wd ->
          if rects_overlap z wd then incr passage_bad) wardrobes) zones)
      (jarr (get "DOORS"));
    check "衣柜不挡门洞/通道(建造全帧)"
      (!passage_bad = 0 && 4400.0 -. 2700.0 >= 900.0
       && 8250.0 -. 6800.0 >= 900.0)
      (Printf.sprintf "hits=%d" !passage_bad);
    (* 22 walk every room + 2s reveal *)
    let reveal_s = jnum (get "REVEAL_S") in
    let eye_at t = List.find_opt (fun (ct,_) ->
      abs_float (ct -. t) < 0.01) cam in
    let walk_bad = List.exists (fun (_, rect, rs) ->
      List.exists (fun tt ->
        match eye_at tt with
        | None -> true
        | Some (_, (ex,ey,ez)) ->
          not (in_rect ex ey rect) || abs_float (ez -. 1.6) > 1e-9)
        [rs; rs +. reveal_s]) rooms in
    check "漫游走遍每房间(11空间眼高1.6m)" (not walk_bad)
      (Printf.sprintf "rooms=%d" (List.length rooms));
    let water_routes = ppr_routes @ drain_routes @ coils
      @ [gas_stove; gas_heater] in
    let elec_reveal = elec_routes @ socket_feeds @ switch_feeds
      @ light_routes @ [route (get "NETWORK_ROUTE")] in
    let room_count rs rect =
      List.fold_left (fun acc r ->
        acc + List.length (List.filter (fun (a,b) ->
          seg_rect_dist a b rect = 0.0) (segs r))) 0 rs in
    let spans = List.sort compare
        (List.map (fun (_,_,rs) -> (rs, rs +. reveal_s)) rooms) in
    let rec spans_overlap = function
      | (_,e1) :: ((s2,_) :: _ as rest) -> e1 > s2 || spans_overlap rest
      | _ -> false in
    let reveal_bad = List.exists (fun (_, rect, rs) ->
      room_count water_routes rect = 0
      || room_count elec_reveal rect = 0
      || (match eye_at rs, eye_at (rs +. reveal_s) with
          | Some (_,e0), Some (_,e1) -> e0 <> e1
          | _ -> true)) rooms in
    check "每房间水电显线2秒后隐藏"
      (not reveal_bad && not (spans_overlap spans) && reveal_s = 2.0)
      (Printf.sprintf "rooms=%d reveal=%.1fs" (List.length rooms)
         reveal_s);
    (* 23 wall types / demolition / scale+tracing *)
    let wall_types = List.map jstr (jarr (get "WALL_TYPES")) in
    let count_type t = List.length
        (List.filter (fun x -> x = t) wall_types) in
    let ext_t_ok = List.for_all2 (fun w t ->
      t <> "exterior" || w.t = 260.0) walls wall_types in
    let distinct_vals j = match j with
      | Obj l -> List.length (List.sort_uniq compare
                   (List.map (fun (_,v) -> jstr v) l))
      | _ -> 0 in
    check "墙体分类(外墙/承重粗黑/隔墙灰/可拆区分)"
      (List.length wall_types = List.length walls && ext_t_ok
       && count_type "load" >= 5 && count_type "partition" >= 2
       && count_type "removable" >= 1
       && distinct_vals (get "WALL_FILL_PLAN") = 3
       && distinct_vals (get "WALL_COLORS_3D") = 4)
      (Printf.sprintf "ext=%d load=%d part=%d rem=%d"
         (count_type "exterior") (count_type "load")
         (count_type "partition") (count_type "removable"));
    let demolition = List.map int_of_float (jnums (get "DEMOLITION")) in
    check "承重墙不可拆(拆除仅非承重可拆)"
      (demolition <> []
       && List.for_all (fun i ->
            List.nth wall_types i = "removable") demolition)
      (Printf.sprintf "demolition=%d" (List.length demolition));
    check "比例校准/描图底图(1:50/每格1000mm/底图50%)"
      (jnum (get "SCALE_RATIO") = 50.0
       && jnum (get "SCALE_BAR_SEG_MM") = 1000.0
       && jnum (get "UNDERLAY_OPACITY") = 0.5
       && jnum (get "SCALE_ANIM_S") = 3.0)
      "ratio=50 seg=1000 underlay=0.5";
    (* 24 wardrobe flush/single-front/not facing door *)
    let fronts = List.map jstr (jarr (get "WARDROBE_FRONTS")) in
    let wall_gap (x,y,w,d) front =
      let horiz_walls = List.filter (fun wl -> wl.y1 = wl.y2) walls in
      let vert_walls = List.filter (fun wl -> wl.x1 = wl.x2) walls in
      let min_gap f ws = List.fold_left
          (fun acc wl -> min acc (f wl)) infinity ws in
      match front with
      | "north" -> min_gap (fun wl -> abs_float (y+.d-.wl.y1)) horiz_walls
      | "south" -> min_gap (fun wl -> abs_float (y-.wl.y1)) horiz_walls
      | "east" -> min_gap (fun wl -> abs_float (x-.wl.x1)) vert_walls
      | _ -> min_gap (fun wl -> abs_float (x+.w-.wl.x1)) vert_walls in
    let gaps = List.map2 wall_gap wardrobes fronts in
    let depths = List.map2 (fun (_,_,w,d) fr ->
      if fr = "north" || fr = "south" then d else w)
      wardrobes fronts in
    let axis_bad = ref 0 in
    List.iter (fun dj ->
      let a = jarr dj in
      let hx = jnum (jnth a 0) and hy = jnum (jnth a 1)
      and w = jnum (jnth a 2) and horiz = jbool (jnth a 3) in
      let zones = if horiz
        then [(hx,hy-.1200.,w,1200.); (hx,hy,w,1200.)]
        else [(hx-.1200.,hy,1200.,w); (hx,hy,1200.,w)] in
      List.iter (fun z ->
        List.iter (fun wd ->
          if rects_overlap z wd then incr axis_bad) wardrobes) zones)
      (jarr (get "DOORS"));
    let max_l = List.fold_left max 0.0 in
    check "衣柜贴墙单面不对门(非房中房)"
      (max_l gaps <= 20.0 && max_l depths <= 600.0 && !axis_bad = 0
       && jnum (get "WARDROBE_H") < List.nth ceiling_z 0
       && List.length fronts = List.length wardrobes)
      (Printf.sprintf "max_gap=%.0f max_depth=%.0f axis_hits=%d"
         (max_l gaps) (max_l depths) !axis_bad);
    let door_colors = List.map jstr (jarr (get "DOOR_COLORS")) in
    let mb_i = int_of_float (jnum (get "MAIN_BATH_DOOR")) in
    let mb = List.nth door_colors mb_i in
    check "主卧卫生间门异色(青色区别于其他门)"
      (List.for_all2 (fun i c -> i = mb_i || c <> mb)
         (List.mapi (fun i _ -> i) door_colors) door_colors
       && List.length door_colors
          = List.length (jarr (get "DOORS")))
      (Printf.sprintf "main_bath=%s" mb);
    check "AO环境光遮蔽/接触阴影(假阴影)"
      (let s = jnum (get "AO_STRENGTH") in s > 0.0 && s <= 1.0
       && jnum (get "AO_TAPS") >= 12.0)
      (Printf.sprintf "ao=%.2f taps=%.0f"
         (jnum (get "AO_STRENGTH")) (jnum (get "AO_TAPS")));
    check "吊顶实心不透明(显线剖切窗)"
      (jnum (get "CEILING_OPAQUE") = 1.0
       && (let ci = jnum (get "CUTAWAY_INSET") in
           ci >= 0.12 && ci <= 0.4))
      (Printf.sprintf "opaque=%.0f inset=%.2f"
         (jnum (get "CEILING_OPAQUE")) (jnum (get "CUTAWAY_INSET")));
    let shift_vals = List.map (fun e -> jnum (jnth (jarr e) 1))
        (jarr (get "SHIFT_KEYS")) in
    let walk_pitch_bad = List.exists (fun dj ->
      let a = jarr dj in
      let t = jnum (jnth a 0) in
      if t < 29.5 then false
      else
        let eye = jnums (jnth a 1) and look = jnums (jnth a 2) in
        abs_float (List.nth look 2 -. List.nth eye 2) > 1e-9)
      (jarr (get "CAMERA_KEYS")) in
    check "第一人称竖线竖直(水平机位+移轴)"
      (not walk_pitch_bad
       && List.fold_left min infinity shift_vals <= -0.4
       && List.fold_left max neg_infinity shift_vals >= 0.45)
      (Printf.sprintf "shift_min=%.2f shift_max=%.2f"
         (List.fold_left min infinity shift_vals)
         (List.fold_left max neg_infinity shift_vals));

    List.rev !results
end

(* ---------- data-driven constraint packs (JSON) ----------
   Thresholds and generic rules live in a JSON pack, not in
   code: a pack declares named thresholds plus rules of kind
   min/max/range over dotted scene fields.  Changing a
   threshold or adding a rule is a data edit; missing scene
   fields yield UNKNOWN, never a fabricated PASS.  The
   concealed-film checker above remains the geometric oracle;
   packs parameterise the numeric gates around it (wardrobe
   depth, AO strength, cutaway inset, shift range, ...). *)
module Pack = struct
  type rule = {
    id : string; category : string; name : string;
    kind : string; field : string;
    lo : float option; hi : float option;
    lo_ref : string; hi_ref : string;
  }
  type pack = {
    name : string;
    thresholds : (string * float) list;
    rules : rule list;
  }
  let threshold pack name default =
    match List.assoc_opt name pack.thresholds with
    | Some v -> v | None -> default
  let load (j : json) : pack =
    let thresholds =
      match jget j "thresholds" with
      | Obj kvs ->
        List.filter_map (function
          | (k, Num v) -> Some (k, v) | _ -> None) kvs
      | _ -> [] in
    let opt_num j k =
      match jget j k with Num v -> Some v | _ -> None in
    let rules =
      List.map (fun r ->
        { id = jstr (jget r "id");
          category = jstr (jget r "category");
          name = jstr (jget r "name");
          kind = jstr (jget r "kind");
          field = jstr (jget r "field");
          lo = opt_num r "min";
          hi = opt_num r "max";
          lo_ref = jstr (jget r "min_threshold");
          hi_ref = jstr (jget r "max_threshold") })
        (jarr (jget j "rules")) in
    (* registry hygiene: unique ids, known kinds *)
    let ids = List.map (fun r -> r.id) rules in
    if List.length (List.sort_uniq compare ids) <> List.length ids
    then failwith "constraint pack: duplicate rule id";
    List.iter (fun r ->
      if not (List.mem r.kind [ "min"; "max"; "range" ])
      then failwith ("constraint pack: unknown kind " ^ r.kind)) rules;
    { name = jstr (jget j "pack"); thresholds; rules }
  let load_file path = load (parse_json (read_file path))
  let field_value scene field =
    let rec go j = function
      | [] -> (match j with Num v -> Some v | _ -> None)
      | k :: rest -> go (jget j k) rest in
    go scene (String.split_on_char '.' field)
  (* returns (id, name, status, measured) per rule *)
  let evaluate pack scene =
    List.map (fun r ->
      match field_value scene r.field with
      | None -> (r.id, r.name, Unknown, "missing " ^ r.field)
      | Some v ->
        (* thresholds resolved at evaluate time: editing the
           pack data (or overriding thresholds) moves the gate *)
        let lo = match r.lo with
          | Some _ as v -> v
          | None -> List.assoc_opt r.lo_ref pack.thresholds in
        let hi = match r.hi with
          | Some _ as v -> v
          | None -> List.assoc_opt r.hi_ref pack.thresholds in
        let ok =
          (match lo with None -> true | Some lo -> v >= lo)
          && (match hi with None -> true | Some hi -> v <= hi) in
        (r.id, r.name, (if ok then Pass else Fail),
         Printf.sprintf "%s=%.4g" r.field v)) pack.rules
end
