open Tidescript
open Opendrop_bigraph

let dot_output_dir = "dot_output"

let () =
  print_endline "running test";
  if not (Sys.file_exists dot_output_dir) then Sys.mkdir dot_output_dir 0o755;
  let out f = Filename.concat dot_output_dir f in

  (* The full board: structure only, every fluxel an empty site *)
  let layout = Board.opendrop in
  let g = Board.build layout in
  Render.write ~title:"OpenDrop board (structure)" (out "opendrop_abstract.dot") (fst g);

  (* An example state:
     - both heat zones at 95 °C
     - a droplet just dispensed from the top-left reservoir, the next pad
       active to pull it onto the board
     - a droplet in the first heat zone
     - a droplet in the lower right, with its left-hand neighbour active *)
  let state_of p =
    let base = if Board.in_zone layout p then { Fluxel.idle with heat = Some 95.0 } else Fluxel.idle in
    match p with
    | (1, -1) -> { base with has_droplet = true }
    | (1, 0) -> { base with is_active = true }
    | (3, 4) -> { base with has_droplet = true }
    | (6, 12) -> { base with has_droplet = true }
    | (6, 11) -> { base with is_active = true }
    | _ -> base
  in
  let s0 = Board.fill g state_of in
  Render.write ~title:"OpenDrop board (example state)" (out "opendrop_state.dot") s0;

  (* Rules still apply on the full board *)
  List.iter
    (fun (n, r) -> Printf.printf "%s valid: %b\n" n (Fluxel.R.is_valid_react r))
    Fluxel.[ ("activate", activate); ("deactivate", deactivate); ("heat_on 65", heat_on 65.0);
             ("heat_off", heat_off); ("set_temp 95", set_temp 95.0) ];
  match Fluxel.R.apply s0 [ Fluxel.heat_off ] with
  | Some s1 -> Render.write ~title:"OpenDrop board (after one heat_off)" (out "opendrop_after_heat_off.dot") s1
  | None -> print_endline "heat_off: no match"
