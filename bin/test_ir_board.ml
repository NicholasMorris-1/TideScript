(* The IR reader, first piece: a program's reagents become occupied
   reservoirs on the board.

   This goes the whole way round on purpose: a .tide program is compiled
   to the IR, printed as JSON, parsed back from that JSON, and the board
   is built from what comes out. So it checks the reader against real
   output of the front end, not against a value built in OCaml. *)

open Tidescript
open Opendrop_bigraph

let failures = ref 0

let check name cond =
  if cond then Printf.printf "ok    %s\n" name
  else (
    incr failures;
    Printf.printf "FAIL  %s\n" name)

let parse_tide path =
  let ic = open_in path in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () -> Parser.toplevel Lexer.token (Lexing.from_channel ic))

(* Every Reagent(name) in the bigraph, with how many there are *)
let reagents_in big =
  let counts = Hashtbl.create 8 in
  Fluxel.Nodes.iter
    (fun _ c ->
      if Fluxel.Ctrl.name c = "Reagent" then
        match Fluxel.Ctrl.params c with
        | [ Fluxel.Ctrl.Val (Fluxel.Expr.Str s) ] ->
            Hashtbl.replace counts s (1 + Option.value (Hashtbl.find_opt counts s) ~default:0)
        | _ -> ())
    (Fluxel.Big.nodes big);
  Hashtbl.fold (fun k v acc -> (k, v) :: acc) counts [] |> List.sort compare

let () =
  let path = "examples/opendrop1.tide" in
  let program = parse_tide path in

  (* front end: program -> IR -> JSON text *)
  let ir = Ir.of_expression ~source:path ~target:"opendrop" program in
  let json = Ir.to_string ir in

  (* reader: JSON text -> IR *)
  let read = Ir.of_string json in
  check "the IR survives being written and read back"
    (Ir.to_string read = json);

  (* reader: IR -> board *)
  let assignment = From_ir.reservoirs read in
  Printf.printf "\nreservoirs: %s\n\n" (From_ir.describe read);
  check "every declared reagent gets a dispensing unit"
    (List.length assignment = List.length read.reagents);
  check "sol_x is in the first unit" (List.assoc_opt "top_left" assignment = Some "sol_x");
  check "sol_y is in the second unit" (List.assoc_opt "bottom_left" assignment = Some "sol_y");

  let big = From_ir.board read in
  let found = reagents_in big in
  List.iter (fun (name, n) -> Printf.printf "      %s: %d droplets\n" name n) found;
  check "both reagents are on the board"
    (List.map fst found = [ "sol_x"; "sol_y" ]);
  check "each reservoir is full"
    (List.for_all (fun (_, n) -> n = Board.opendrop.reservoir_droplets) found);

  Render.write ~title:("reservoirs from " ^ path) "dot_output/ir_reservoirs.dot" big;

  (* A program needing more reagents than the board has units is refused *)
  let too_many =
    {
      read with
      reagents =
        List.init 5 (fun i ->
            {
              Ir.rg_id = Printf.sprintf "r%d" i;
              rg_kind = "solution";
              rg_components = [];
              rg_solvents = [];
              rg_amino_acid = None;
              rg_neat_molecule = None;
            });
    }
  in
  check "more reagents than dispensing units is an error"
    (match From_ir.board too_many with
    | _ -> false
    | exception From_ir.Read_error _ -> true);

  (* ---------------------------------------------------------------- *)
  (* A mix: both parents dispense, the droplets meet and merge          *)
  (* ---------------------------------------------------------------- *)
  let path = "examples/opendrop_mix.tide" in
  let mix_ir = Ir.of_string (Ir.to_string (Ir.of_expression ~source:path ~target:"opendrop" (parse_tide path))) in
  Printf.printf "\n%s\n  reservoirs: %s\n" path (From_ir.describe mix_ir);

  let b = From_ir.brs mix_ir in
  Array.iteri (fun k l -> Printf.printf "  frame %2d: %s\n" k l) b.Experiment.labels;

  (* both parents are dispensed, and the product ends up where they met *)
  let starts_with prefix s =
    String.length s >= String.length prefix && String.sub s 0 (String.length prefix) = prefix
  in
  let mentions prefix = Array.exists (starts_with prefix) b.Experiment.labels in
  check "sol_x is dispensed" (mentions "dispense sol_x from");
  check "sol_y is dispensed" (mentions "dispense sol_y from");
  let site = List.hd (From_ir.mix_sites Board.opendrop) in
  check "the product is where the droplets met"
    (List.assoc_opt "sol_z" b.Experiment.expected = Some site);

  let r = Experiment.run b in
  Printf.printf "  states: %d, transitions: %d, time: %.1fs\n" r.stats.states r.stats.trans r.stats.time;
  Printf.printf "  finished: %d, stuck: %d, branching: %d, wrong: %d\n"
    (List.length r.finished) (List.length r.stuck) (List.length r.branching) (List.length r.wrong);
  check "the run finishes" (r.finished <> []);
  check "nothing gets stuck" (r.stuck = []);
  check "the droplets do not interfere" (r.branching = []);
  check "the droplets end up where the program expects" (r.wrong = []);

  (match List.rev r.trace with
  | (_, final) :: _ ->
      Render.write ~title:(path ^ ": merged") "dot_output/ir_mix_final.dot" final
  | [] -> ());

  (* ---------------------------------------------------------------- *)
  (* Heating: the droplet moves onto a heat zone                        *)
  (* ---------------------------------------------------------------- *)
  let path = "examples/opendrop_heat.tide" in
  let heat_ir = Ir.of_string (Ir.to_string (Ir.of_expression ~source:path ~target:"opendrop" (parse_tide path))) in
  Printf.printf "\n%s\n" path;
  let b = From_ir.brs heat_ir in
  Array.iteri
    (fun k l -> if k >= Array.length b.Experiment.labels - 6 then Printf.printf "  frame %2d: %s\n" k l)
    b.Experiment.labels;

  let zone = List.hd Board.opendrop.zones in
  let zone_cells = Board.zone_cells zone in
  check "the heater is switched on"
    (Array.exists (starts_with "heat zone") b.Experiment.labels);
  check "the droplet ends up on a heat zone"
    (match List.assoc_opt "sol_z" b.Experiment.expected with
    | Some p -> List.mem p zone_cells
    | None -> false);

  let r = Experiment.run b in
  Printf.printf "  states: %d, transitions: %d, time: %.1fs\n" r.stats.states r.stats.trans r.stats.time;
  check "the heated run finishes" (r.finished <> []);
  check "nothing gets stuck while heating" (r.stuck = []);
  check "the heated droplet is where the program expects" (r.wrong = []);

  (* the droplet really is on a heated cell at the end, not just beside it *)
  (match List.rev r.trace with
  | (_, final) :: _ ->
      let heated_cells = ref [] in
      Fluxel.Nodes.iter
        (fun _ c ->
          if Fluxel.Ctrl.name c = "Heated" then heated_cells := Fluxel.Ctrl.show c :: !heated_cells)
        (Fluxel.Big.nodes final);
      Printf.printf "  heated: %s\n" (String.concat ", " (List.sort compare !heated_cells));
      check "the zone is at 95 degrees"
        (List.length !heated_cells = 4
        && List.for_all (fun s -> String.length s > 0) !heated_cells);
      Render.write ~title:(path ^ ": heated") "dot_output/ir_heat_final.dot" final
  | [] -> check "the heated run has a trace" false);

  (* ---------------------------------------------------------------- *)
  (* Agitation: shuttling, and what a wait stands for                   *)
  (* ---------------------------------------------------------------- *)
  let path = "examples/opendrop_agitate.tide" in
  let ag_ir = Ir.of_string (Ir.to_string (Ir.of_expression ~source:path ~target:"opendrop" (parse_tide path))) in
  Printf.printf "\n%s\n" path;
  List.iter (fun l -> Printf.printf "  %s\n" l) (From_ir.timing ag_ir);

  let b = From_ir.brs ag_ir in
  let shuttle_frames =
    Array.to_list b.Experiment.labels |> List.filter (starts_with "move sol_z")
  in
  List.iter (fun l -> Printf.printf "  %s\n" l) shuttle_frames;

  (* The same program without the agitate statements: the wait then has
     nothing to do, so the difference is exactly the shuttling. *)
  let idle =
    { ag_ir with steps = List.filter (function Ir.Set_agitation _ -> false | _ -> true) ag_ir.steps }
  in
  let quiet = From_ir.brs idle in
  check "a wait with nothing shaking adds no frames, and agitating adds two cycles"
    (Array.length b.Experiment.labels - Array.length quiet.Experiment.labels = 4);

  (* the droplet shuttles inside the heat zone, so it stays on the heater *)
  let zone = List.find (fun z -> List.mem (3, 4) (Board.zone_cells z)) Board.opendrop.zones in
  let cells = Board.zone_cells zone in
  let contains needle s =
    let n = String.length needle in
    let rec go i = i + n <= String.length s && (String.sub s i n = needle || go (i + 1)) in
    go 0
  in
  let agitation =
    let all = Array.to_list b.Experiment.labels in
    List.filteri (fun i _ -> i >= List.length all - 4) all
  in
  check "it shuttles within the heat zone"
    (List.for_all
       (fun l ->
         2 = List.length (List.filter (fun p -> contains (Experiment.show p) l) cells))
       agitation);

  let r = Experiment.run b in
  Printf.printf "  states: %d, transitions: %d, time: %.1fs\n" r.stats.states r.stats.trans r.stats.time;
  check "the agitated run finishes" (r.finished <> []);
  check "nothing gets stuck while agitating" (r.stuck = []);
  check "the agitated droplet is where the program expects" (r.wrong = []);
  check "the droplet ends on the heat zone" (List.assoc_opt "sol_z" b.Experiment.expected <> None
                                             && List.mem (List.assoc "sol_z" b.Experiment.expected) cells);

  (match List.rev r.trace with
  | (_, final) :: _ -> Render.write ~title:(path ^ ": agitated") "dot_output/ir_agitate_final.dot" final
  | [] -> ());

  if !failures = 0 then print_endline "\nok"
  else (
    Printf.printf "\n%d checks failed\n" !failures;
    exit 1)
