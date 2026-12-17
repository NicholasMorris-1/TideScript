(* This unit shadows the dependency's Bigraph wrapper module. *)
module Big = Bigraph__Big
module Ctrl = Bigraph__Ctrl
module Face = Bigraph__Face
module Solver = Bigraph__Solver
module Brs = Bigraph__Brs
module Fun = Bigraph__Fun
module Ts = Bigraph__Ts
module Tikz = Bigraph__Tikz
module Pbrs = Bigraph__Pbrs
module Sbrs = Bigraph__Sbrs
module TS = Bigraph__Ts



let ion_a = Bigraph__Big.ion (Face.make ["a"]) (Ctrl.make "A" 1)

let ion_b = Big.ion Face.empty (Ctrl.make "B" 0)

let nest_1 = Big.nest ion_a Big.one

let nest_2 = Big.nest ion_b Big.one

let par_1 = Big.par (Big.nest ion_a Big.one) (Big.nest ion_b Big.one)

let tens_1 = Big.tens (Big.nest ion_a Big.one) (Big.nest ion_b Big.one)

let f = Face.make ["x"]

let id_f = Big.id (Big.Inter (1,f))

let b =
  Big.nest
      (Big.ion (Face.make [ "a" ]) (Ctrl.make "A" 1))
      (Big.nest
         (Big.ion Face.empty (Ctrl.make "Snd" 0))
         (Big.par
            (Big.nest
               (Big.ion (Face.make [ "a"; "v_a" ]) (Ctrl.make "M" 2))
               Big.one)
            (Big.nest
               (Big.ion Face.empty (Ctrl.make "Rcv" 0))
               (Big.nest (Big.ion Face.empty (Ctrl.make "Fun" 0)) Big.one))));;


module S = Solver.Make_SAT (Solver.MC)

let s0 =
    Big.nest
      (Big.ion (Face.make [ "ch" ]) (Ctrl.make "Server" 1))
      (Big.par
         (Big.nest (Big.ion (Face.make [ "ch" ]) (Ctrl.make "Client" 1)) Big.one)
         (Big.par
            (Big.nest (Big.ion (Face.make [ "ch" ]) (Ctrl.make "Client" 1)) Big.one)
            (Big.nest (Big.ion Face.empty (Ctrl.make "Idle" 0)) Big.one)))

let pattern =
  Big.ion (Face.make [ "ch" ]) (Ctrl.make "Client" 1)

let result = S.occurs ~target:s0 ~pattern


module R = Brs.Make(S)

let rdx =
  Big.ion (Face.make [ "ch" ]) (Ctrl.make "Client" 1)

 let rct =
    Big.ion (Face.make [ "ch" ]) (Ctrl.make "Active" 0)

 let rule =
    R.parse_react_unsafe ~name:"activate" ~lhs:rdx ~rhs:rct
      () (Some (Fun.of_list [ (0, 0) ]))

let validity_result = R.is_valid_react rule

let (stepped, total) = R.step s0 [ rule ]

let r2 = R.apply s0 [ rule ]

let r3 = R.fix s0 [ rule ]

let pc = R.P_class [ rule ]

(* Explore the client/server example independently of the chemistry model. *)
let (bigraph_transition_system, bigraph_transition_system_stats) =
  try R.bfs ~s0:s0 ~priorities:[pc] ~predicates:[]
        ~max:50 (fun _ _ -> ())
  with R.MAX (g, s) -> (g,s)

let server_transition_system = bigraph_transition_system
let server_transition_system_stats = bigraph_transition_system_stats
let ts = server_transition_system
let stats = server_transition_system_stats

let chemical_solution =
  Big.nest
    (Big.ion Face.empty (Ctrl.make "Solution" 0))
    (Big.par
       (Big.nest (Big.ion Face.empty (Ctrl.make "Peptide" 0)) Big.one)
       (Big.par
          (Big.nest (Big.ion Face.empty (Ctrl.make "Molecule" 0)) Big.one)
          (Big.par
             (Big.nest (Big.ion Face.empty (Ctrl.make "DMF" 0)) Big.one)
             (Big.nest (Big.ion Face.empty (Ctrl.make "ReadyToMix" 0))
                Big.one))))

let chemistry_reaction name before after =
  R.parse_react_unsafe ~name
    ~lhs:(Big.ion Face.empty (Ctrl.make before 0))
    ~rhs:(Big.ion Face.empty (Ctrl.make after 0))
    () None

let chemistry_reactions =
  [
    chemistry_reaction "mix" "ReadyToMix" "Mixed";
    chemistry_reaction "set_temperature" "Mixed" "TemperatureAdjusted";
    chemistry_reaction "agitate" "TemperatureAdjusted" "Agitated";
    chemistry_reaction "incubate" "Agitated" "Conjugated";
  ]

let chemistry_priority = R.P_class chemistry_reactions

(* The stages model the mix, temperature change, agitation, and incubation
   in examples/test1.tide; the peptide, molecule, and solvent persist. *)
let (chemistry_transition_system, chemistry_transition_system_stats) =
  try
    R.bfs ~s0:chemical_solution ~priorities:[ chemistry_priority ]
      ~predicates:[] ~max:50 (fun _ _ -> ())
  with R.MAX (graph, stats) -> (graph, stats)

let example_transition_system = chemistry_transition_system
let example_transition_system_stats = chemistry_transition_system_stats

module WP = Pbrs.Make (S)
let wr =
    WP.parse_react_unsafe ~name:"tick" ~lhs:rdx ~rhs:rct
      7.0
      (Some (Fun.of_list [ (0, 0) ]))

module WS = Sbrs.Make (S)
let sr =
    WS.parse_react_unsafe ~name:"decay" ~lhs:rdx ~rhs:rct
      1.0
      (Some (Fun.of_list [ (0, 0) ]))


let output_to_dot bigraph filename =
  let oc = open_out filename in
  Big.to_dot bigraph  "b" |> output_string oc;
  close_out oc

(* Create [dir] (and any missing parents) if it does not exist yet. *)
let rec ensure_dir dir =
  if dir <> "" && dir <> "." && dir <> "/" && not (Sys.file_exists dir) then (
    ensure_dir (Filename.dirname dir);
    try Sys.mkdir dir 0o755 with Sys_error _ when Sys.is_directory dir -> ())

let save_dot_to_dir bigraph dir filename =
  ensure_dir dir;
  let path = Filename.concat dir filename in
  let oc = open_out path in
  Big.to_dot bigraph "b" |> output_string oc;
  close_out oc


let output_to_tikz bigraph filename =
  let oc = open_out filename in
  Tikz.big_to_tikz bigraph  |> output_string oc;
  close_out oc

let save_tikz_to_dir bigraph dir filename =
  ensure_dir dir;
  let path = Filename.concat dir filename in
  let oc = open_out path in
  Tikz.big_to_tikz bigraph |> output_string oc;
  close_out oc

(* Export each state in a generated transition system. *)
let save_ts_to_dot ts dir =
  R.iter_states
    (fun id state ->
      let filename = "state_" ^ string_of_int id ^ ".dot" in
      save_dot_to_dir state dir filename)
    ts

let save_ts_to_tikz ts dir =
  R.iter_states
    (fun id state ->
      let filename = "state_" ^ string_of_int id ^ ".tex" in
      save_tikz_to_dir state dir filename)
    ts

let save_ts_to_dir ts dir name =
  R.iter_states
    (fun id state ->
      let basename = Printf.sprintf "%s_state_%d" name id in
      save_dot_to_dir state dir (basename ^ ".dot");
      save_tikz_to_dir state dir (basename ^ ".tex"))
    ts
