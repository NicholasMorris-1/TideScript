(* Checks for the OpenDrop bigraph model (lib/opendrop_bigraph).

   Usage:
     dune exec test_opendrop               small 2x3 grid, then the full 8x14
     dune exec test_opendrop -- ROWS COLS  also check a ROWS x COLS grid

   For each grid it checks the node counts, the link structure (shared links
   between neighbours, single-port links on the border) and that a
   "move east" reaction rule moves a droplet onto an energised electrode. *)

open Tidescript.Opendrop_bigraph
module Big = Bigraph__Big
module Ctrl = Bigraph__Ctrl
module Face = Bigraph__Face
module Fun = Bigraph__Fun
module Link = Bigraph__Link
module Nodes = Bigraph__Nodes
module IntSet = Bigraph__IntSet
module Solver = Bigraph__Solver
module Brs = Bigraph__Brs
module Tikz = Bigraph__Tikz
module S = Solver.Make_SAT (Solver.MC)
module R = Brs.Make (S)

(* ---------- tiny check harness ---------- *)

let failures = ref 0
let passes = ref 0

let check name ok =
  if ok then incr passes
  else (
    incr failures;
    Printf.printf "  FAIL: %s\n" name)

let check_int name ~expected actual =
  if expected = actual then incr passes
  else (
    incr failures;
    Printf.printf "  FAIL: %s (expected %d, got %d)\n" name expected actual)

(* ---------- helpers ---------- *)

let count ctrl b = IntSet.cardinal (Nodes.find_all ctrl (Big.nodes b))

(* (links with one port, links with two ports, links with more) *)
let link_port_profile b =
  Link.fold
    (fun e (one, two, more) ->
      match Bigraph__Ports.cardinal (Link.edge_ports e) with
      | 1 -> (one + 1, two, more)
      | 2 -> (one, two + 1, more)
      | _ -> (one, two, more + 1))
    (Big.link b) (0, 0, 0)

let site = Big.id (Big.Inter (1, Face.empty))

(* Move a droplet one cell east, onto an Active electrode:

     Fluxel.(East{x} | Inactive | Droplet.[0] | [1])
       || Fluxel.(West{x} | Active | [2])
   ->
     Fluxel.(East{x} | Inactive | [1])
       || Fluxel.(West{x} | Active | Droplet.[0] | [2])  *)
let move_east =
  let fl children = Big.nest (Big.ion Face.empty Fluxel.c_fluxel) (Fluxel.par_all children) in
  let drop = Big.nest (Big.ion Face.empty Fluxel.c_droplet) site in
  let east = Fluxel.port Fluxel.c_east "x" and west = Fluxel.port Fluxel.c_west "x" in
  let off = Fluxel.state ~active:false and on = Fluxel.state ~active:true in
  R.parse_react_unsafe ~name:"move east"
    ~lhs:(Big.ppar (fl [ east; off; drop; site ]) (fl [ west; on; site ]))
    ~rhs:(Big.ppar (fl [ east; off; site ]) (fl [ west; on; drop; site ]))
    ()
    (Some (Fun.of_list [ (0, 1); (1, 0); (2, 2) ]))

(* ---------- tests ---------- *)

let test_structure ~rows ~cols =
  let cells = rows * cols in
  let b = Grid.grid ~rows ~cols (fun _ _ -> (false, None)) in
  check "empty board is ground" (Big.is_ground b);
  check_int "Grid nodes" ~expected:1 (count Grid.c_grid b);
  check_int "Fluxel nodes" ~expected:cells (count Fluxel.c_fluxel b);
  List.iter
    (fun (n, c) -> check_int (n ^ " ports") ~expected:cells (count c b))
    Fluxel.
      [ ("West", c_west); ("East", c_east); ("North", c_north); ("South", c_south) ];
  check_int "Inactive electrodes" ~expected:cells (count Fluxel.c_inactive b);
  check_int "Active electrodes" ~expected:0 (count Fluxel.c_active b);
  check_int "total nodes" ~expected:(1 + (6 * cells)) (Nodes.size (Big.nodes b));
  let one, two, more = link_port_profile b in
  check_int "shared (2-port) links" ~expected:((rows * (cols - 1)) + ((rows - 1) * cols)) two;
  check_int "border (1-port) links" ~expected:((2 * rows) + (2 * cols)) one;
  check_int "links with >2 ports" ~expected:0 more;
  check_int "outer names" ~expected:(one + two)
    (Face.cardinal (Big.face_of_inter (Big.outer b)))

let test_contents ~rows ~cols =
  let b =
    Grid.grid ~rows ~cols (fun r c ->
        match (r, c) with
        | 0, 0 -> (false, Some [ "nacl"; "dye" ])
        | 0, 1 -> (true, None)
        | _ -> (false, None))
  in
  check_int "Droplet nodes" ~expected:1 (count Fluxel.c_droplet b);
  check_int "Chem nodes" ~expected:2 (count Fluxel.c_chem b);
  check_int "Active electrodes" ~expected:1 (count Fluxel.c_active b);
  check "board with droplet is ground" (Big.is_ground b)

let test_move ~rows ~cols =
  check "move east rule is valid" (R.is_valid_react move_east);
  let start r c =
    match (r, c) with
    | 0, 0 -> (false, Some [ "nacl" ])
    | 0, 1 -> (true, None)
    | _ -> (false, None)
  and goal r c =
    match (r, c) with
    | 0, 1 -> (true, Some [ "nacl" ])
    | _ -> (false, None)
  in
  let s0 = Grid.grid ~rows ~cols start and expected = Grid.grid ~rows ~cols goal in
  (match R.apply s0 [ move_east ] with
  | None -> check "move east applies" false
  | Some s1 ->
      check "move east applies" true;
      check "droplet ends on (0,1)" (R.equal s1 expected);
      check_int "still one droplet" ~expected:1 (count Fluxel.c_droplet s1);
      check_int "chemical kept" ~expected:1 (count Fluxel.c_chem s1));
  (* No active electrode to the east: the rule must not fire. *)
  let idle = Grid.grid ~rows ~cols (fun r c -> (false, if (r, c) = (0, 0) then Some [] else None)) in
  check "move east blocked without Active neighbour" (R.apply idle [ move_east ] = None)

(* Write [contents] to output/<file>, creating output/ if needed. *)
let write_output file contents =
  (try Unix.mkdir "output" 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let oc = open_out (Filename.concat "output" file) in
  output_string oc contents;
  close_out oc

let write_dot file b = write_output file (Big.to_dot b "opendrop")

(* Standalone LaTeX document; compile with: pdflatex <file>.tex *)
let write_tikz file b = write_output file (Tikz.big_to_tikz b)

let run ~rows ~cols =
  Printf.printf "== %dx%d grid ==\n%!" rows cols;
  let before = !failures in
  let t = Unix.gettimeofday () in
  test_structure ~rows ~cols;
  if cols >= 2 then (
    test_contents ~rows ~cols;
    test_move ~rows ~cols);
  Printf.printf "  %s (%.2fs)\n%!"
    (if !failures = before then "ok" else "FAILED")
    (Unix.gettimeofday () -. t)

let () =
  let sizes =
    match Sys.argv with
    | [| _ |] -> [ (2, 3); (Grid.rows, Grid.cols) ]
    | [| _; r; c |] -> [ (int_of_string r, int_of_string c) ]
    | _ ->
        prerr_endline "usage: test_opendrop [ROWS COLS]";
        exit 2
  in
  List.iter (fun (rows, cols) -> run ~rows ~cols) sizes;
  let small =
    Grid.grid ~rows:2 ~cols:3 (fun r c ->
        match (r, c) with
        | 0, 0 -> (false, Some [ "nacl" ])
        | 0, 1 -> (true, None)
        | _ -> (false, None))
  in
  write_dot "opendrop_small.dot" small;
  write_tikz "opendrop_small.tex" small;
  Printf.printf
    "\n%d passed, %d failed (small grid: output/opendrop_small.dot, output/opendrop_small.tex)\n"
    !passes !failures;
  if !failures > 0 then exit 1
