open Tidescript
(*open Tide_bigraph*)
open Xdlbigraph

(*let () =
  print_endline "Running bigraph test...";
  print_endline(Big.show Tide_bigraph.b);
  print_endline(Bool.to_string result);
  print_endline(Bool.to_string(validity_result));
  print_endline("Reachable states: " ^ string_of_int (List.length stepped));
  print_endline
    ("Bigraph example states: "
    ^ string_of_int bigraph_transition_system_stats.states);
  print_endline
    ("Chemical protocol states: "
    ^ string_of_int chemistry_transition_system_stats.states);
  save_dot_to_dir s0 "output" "initial_state.dot";
  save_tikz_to_dir s0 "output" "initial_state.tex";
  save_ts_to_dir bigraph_transition_system "output" "bigraph_example";
  save_ts_to_dir chemistry_transition_system "output" "conjugation";
*)

let () =
  print_endline "Running xdl bigraph test...";
  execute_procedure
