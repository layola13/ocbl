(* Material balls sheet: every procedural interior material,
   generated pipe, no texture images. Pure OCaml. *)
let mats = [
  "herringbone"; "plank_floor"; "walnut"; "oak_wood"; "rattan";
  "marble"; "green_marble"; "travertine"; "microcement";
  "polished_slab"; "art_paint"; "fabric"; "linen";
  "boucle_cushion"; "sheer_curtain"; "blinds"; "carpet";
  "carpet_pattern"; "leather"; "black_leather"; "brushed_gold";
  "black_metal"; "chrome"; "brushed_steel"; "glass";
  "fluted_glass"; "mirror"; "ceramic_glaze"; "plaster_paint";
  "leaf"; "dried_flower"; "paper"; "acrylic"; "emissive_shade";
  "led_strip"; "screen"; "tv_screen"; "lacquer"; "wall_panel";
  "enamel_white"; "fruit"; "petal_flower"; "coffee_machine";
]
let () =
  let oc = open_out "bench/shots/material_balls.pipe" in
  let pf fmt = Printf.fprintf oc fmt in
  pf "# 43 procedural materials, balls left-to-right top row first\n";
  pf "floor = box(7.6, 5.6, 0.08, at=(0, 0.4, 0), z0=-0.08) | mat(\"microcement\")\n";
  pf "wall = box(7.6, 0.1, 5.4, at=(0, 2.6, 0), z0=0) | mat(color=(0.55,0.54,0.52), roughness=0.9, shader=\"paint\", scale=14, bump=0.3, color2=(0.40,0.39,0.37))\n";
  List.iteri (fun i name ->
    let col = i mod 8 and row = i / 8 in
    let x = -3.15 +. float_of_int col *. 0.9 in
    let z = 4.35 -. float_of_int row *. 0.82 in
    let sc = match name with
      | "herringbone" -> 3.2 | "plank_floor" -> 2.6
      | "rattan" -> 34. | "travertine" -> 5. | "microcement" -> 2.
      | "polished_slab" -> 1.5 | "art_paint" -> 4.
      | "fabric" -> 130. | "linen" -> 95. | "boucle_cushion" -> 62.
      | "sheer_curtain" -> 52. | "blinds" -> 24. | "carpet" -> 170.
      | "carpet_pattern" -> 6. | "leather" | "black_leather" -> 38.
      | "brushed_gold" | "brushed_steel" | "coffee_machine" -> 85.
      | "fluted_glass" -> 58. | "ceramic_glaze" -> 26.
      | "leaf" -> 13. | "dried_flower" | "paper" -> 42.
      | "wall_panel" -> 20. | "screen" -> 130. | "tv_screen" -> 1.7
      | "fruit" -> 19. | "petal_flower" -> 22. | "enamel_white" -> 28.
      | "lacquer" -> 32. | "acrylic" -> 3. | "mirror" -> 2.
      | "emissive_shade" | "led_strip" -> 85. | _ -> 6. in
    pf "ball_%02d = sphere(0.31, at=(%.2f, 0, %.2f)) | mat(\"%s\", scale=%.1f, bump=0.6)\n"
      i x z name sc;
    pf "ped_%02d = cyl(0.20, 0.06, at=(%.2f, 0, %.2f)) | mat(\"black_metal\")\n"
      i x (z -. 0.34);
    pf "lab_%02d = text3d(\"%s\", size=0.075, depth=0.012) | rot(90, 0, 0) | move(%.2f, -0.42, %.2f) | mat(color=(0.16,0.15,0.14), roughness=0.8)\n"
      i (String.uppercase_ascii name) x (z -. 0.47)
  ) mats;
  pf "light(\"area\", at=(-3.5, -4.5, 5.5), look=(0, 0, 2), power=520, size=3)\n";
  pf "light(\"point\", at=(3.5, -3.5, 3.5), power=120, color=(1,0.94,0.86))\n";
  pf "camera((0, -7.6, 2.6), (0, 0.4, 2.15), fov=46)\n";
  pf "render(size=(1280, 900), spp=16, ground=false, exposure=0.92)\n";
  close_out oc;
  Printf.printf "wrote bench/shots/material_balls.pipe %d mats\n"
    (List.length mats)
