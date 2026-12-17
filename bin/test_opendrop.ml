open Tidescript
open Opendrop_bigraph

let dot_output_dir = "dot_output"

let () =
  print_endline "running test";
  if not (Sys.file_exists dot_output_dir) then Sys.mkdir dot_output_dir 0o755;
  let out f = Filename.concat dot_output_dir f in
  let fail msg = prerr_endline ("FAIL: " ^ msg); exit 1 in

  (* The full board: structure only, every fluxel an empty site *)
  let layout = Board.opendrop in
  let g = Board.build layout in
  Render.write ~title:"OpenDrop board (structure)" (out "opendrop_abstract.dot") (fst g);

  (* An example state: heat zones at 95 °C, a droplet in the first zone,
     and a droplet in the lower right with its left-hand neighbour active *)
  let state_of p =
    let base = if Board.in_zone layout p then { Fluxel.idle with heat = Some 95.0 } else Fluxel.idle in
    match p with
    | (3, 4) | (6, 12) -> { base with has_droplet = true }
    | (6, 11) -> { base with is_active = true }
    | _ -> base
  in
  let s0 = Board.fill g state_of in
  Render.write ~title:"OpenDrop board (example state)" (out "opendrop_state.dot") s0;

  (* 1. Movement: the droplet at (6,12) moves onto the active (6,11) *)
  let s1 =
    match Fluxel.R.apply s0 [ Rules.move ] with
    | Some s -> s
    | None -> fail "move did not match"
  in
  Render.write ~title:"After move: (6,12) -> (6,11)" (out "opendrop_after_move.dot") s1;

  (* 2. Dispense from the top-left unit, frame by frame *)
  let frames =
    match Rules.run_dispense Board.top_left s1 with Ok fs -> fs | Error e -> fail e
  in
  List.iteri
    (fun k s ->
      Render.write
        ~title:(Printf.sprintf "Dispense top-left: frame %d" k)
        (out (Printf.sprintf "dispense_top_left_%d.dot" k)) s)
    frames;
  let s2 = List.nth frames (List.length frames - 1) in

  (* Frames only fire in order: frame 3 cannot fire straight after frame 0 *)
  (match Fluxel.R.apply (List.hd frames) [ List.nth (Rules.dispense Board.top_left) 3 ] with
   | None -> print_endline "out-of-order frame correctly blocked"
   | Some _ -> fail "frame 3 fired out of order");

  (* 3. Walk the new droplet off the landing pad (1,1) to (1,2):
        switch (1,2) on, (1,1) off, then let it move. *)
  let step s rule what = match Fluxel.R.apply s [ rule ] with Some s -> s | None -> fail what in
  let s3 = step s2 (Rules.activate_at (1, 2)) "activate (1,2)" in
  let s3 = step s3 (Rules.deactivate_at (1, 1)) "deactivate (1,1)" in
  let s3 = step s3 Rules.move "move (1,1) -> (1,2)" in
  Render.write ~title:"After dispensing and moving the droplet to (1,2)" (out "opendrop_after_dispense_move.dot") s3;

  (* 4. All four units dispense *)
  let all =
    List.fold_left
      (fun s d -> match Rules.run_dispense d s with Ok fs -> List.nth fs (List.length fs - 1) | Error e -> fail e)
      s0 layout.dispensers
  in
  Render.write ~title:"After dispensing from all four units" (out "opendrop_all_dispensed.dot") all;
  print_endline "all rules applied as expected"
