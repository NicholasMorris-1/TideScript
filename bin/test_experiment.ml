open Tidescript
open Opendrop_bigraph
open Experiment

let out_dir = Filename.concat "dot_output" "experiment"

let report name b (r : result) =
  Printf.printf "\n== %s ==\n" name;
  Printf.printf "frames: %d, rules: %d physics + %d steps\n"
    (Array.length b.labels) (List.length b.physics) (List.length b.steps);
  Printf.printf "states: %d, transitions: %d, time: %.1fs%s\n"
    r.stats.states r.stats.trans r.stats.time (if r.complete then "" else " (state limit hit)");
  Printf.printf "finished: %s, stuck: %d, branching: %d\n"
    (if r.finished <> [] then "yes" else "NO") (List.length r.stuck) (List.length r.branching);
  let state i = List.assoc i (Fluxel.R.fold_states (fun j s acc -> (j, s) :: acc) r.graph []) in
  List.iter (fun i -> Printf.printf "  branches at state %d (%s)\n" i (describe b (state i))) r.branching;
  List.iter
    (fun i ->
      let s = state i in
      let next = match step_of s with Some k when k < Array.length b.labels -> b.labels.(k) | _ -> "?" in
      Printf.printf "  stuck at state %d (%s); could not do: %s\n" i (describe b s) next)
    r.stuck;
  List.iter (fun (i, ps) -> Printf.printf "  finished state %d is wrong: %s\n" i (String.concat "; " ps)) r.wrong

let () =
  if not (Sys.file_exists "dot_output") then Sys.mkdir "dot_output" 0o755;
  if not (Sys.file_exists out_dir) then Sys.mkdir out_dir 0o755;

  (* An experiment built from smaller ones *)
  let prepare =
    dispense ~from:Board.top_left "a"
    >> dispense ~from:Board.bottom_left "b"
  in
  let react =
    move "a" (3, 4)                       (* into the first heat zone *)
    >> mix "a" "b" ~into:"ab"
    >> heat (3, 4) 95.0
    >> split "ab" ~into:("ab1", "ab2")
    >> heat_off (3, 4)
  in
  let collect = move "ab1" (1, 3) >> move "ab2" (6, 9) in
  let experiment = prepare >> react >> collect in

  let b = compile ~reagents:[ ("top_left", "A"); ("bottom_left", "B") ] experiment in
  let r = run b in
  report "mix-heat-split experiment" b r;
  List.iter (fun (n, (row, col)) -> Printf.printf "  expect %s at (%d,%d)\n" n row col) b.expected;

  (* Render the run *)
  (* A state with the same Step as the one before it came from physics *)
  let title prev s =
    describe b s ^ if prev <> None && step_of s = prev then "  ·  droplets respond" else ""
  in
  ignore
    (List.fold_left
       (fun (k, prev) (_, s) ->
         Render.write ~title:(title prev s) (Filename.concat out_dir (Printf.sprintf "run_%03d.dot" k)) s;
         (k + 1, step_of s))
       (0, None) r.trace);

  (* An experiment where droplets interfere: "d" passes next to the
     active pad holding "c", so on the way it can be pulled either way *)
  let clash =
    dispense ~from:Board.top_left "c"
    >> move "c" (1, 3)
    >> dispense ~from:Board.top_left "d"
    >> move "d" (2, 1)
    >> move "d" (2, 5)
  in
  let b2 = compile clash in
  let r2 = run b2 in
  report "interfering droplets" b2 r2;
  List.iter (fun (i, s) -> Render.write ~title:(describe b2 s) (Filename.concat out_dir (Printf.sprintf "clash_%03d.dot" i)) s) r2.trace;
  if r.finished = [] || r.stuck <> [] || r.branching <> [] || r.wrong <> [] then (prerr_endline "FAIL: experiment 1"; exit 1);
  if r2.branching = [] || r2.wrong = [] then (prerr_endline "FAIL: interference not detected"; exit 1);
  print_endline "\nok"
