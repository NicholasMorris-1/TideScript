(* A minimal XDL (Chemputer-style) set-up as a bigraph.

   Nodes are hardware only: flasks, pumps, a reactor, a waste vessel.
   Tubing is a link joining ports. Fluid (a reagent) is a node sitting
   inside a vessel. XDL steps that move fluid are reaction rules.

   Equivalent XDL, roughly:

   <Hardware>
     <Component id="flask_a" type="flask"/>
     <Component id="flask_b" type="flask"/>
     <Component id="reactor" type="reactor"/>
     <Component id="waste"   type="waste"/>
     (pumps joining flask_a->reactor, flask_b->reactor, reactor->waste)
   </Hardware>
   <Procedure>
     <Add reagent="A" vessel="reactor"/>
     <Add reagent="B" vessel="reactor"/>
     <Transfer from_vessel="reactor" to_vessel="waste"/>
   </Procedure>
*)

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
module S = Solver.Make_SAT (Solver.MC)
module R = Brs.Make (S)

(* ---------- helpers ---------- *)

(* A node with the given control name, port (link) names and content.
   Arity = number of port names. *)
let container name ports content =
  Big.nest
    (Big.ion (Face.make ports) (Ctrl.make name (List.length ports)))
    content

let leaf name = container name [] Big.one

(* One region containing one site: "whatever else is here". *)
let site = Big.id (Big.Inter (1, Face.empty))

(* ---------- hardware ---------- *)

let flask_a c = container "Flask" [ "fa" ] c
let flask_b c = container "Flask" [ "fb" ] c
let reactor c = container "Reactor" [ "ra"; "rb"; "rw" ] c
let waste c = container "Waste" [ "w" ] c
let pump x y = container "Pump" [ x; y ] Big.one

(* Tubing: each link name joins exactly the ports that share it.
     fa: flask_a -- pump_a      ra: pump_a -- reactor
     fb: flask_b -- pump_b      rb: pump_b -- reactor
     rw: reactor -- pump_w      w : pump_w -- waste                  *)
let lab =
  Big.par (flask_a (leaf "ReagentA"))
    (Big.par (flask_b (leaf "ReagentB"))
       (Big.par (reactor Big.one)
          (Big.par (waste Big.one)
             (Big.par (pump "fa" "ra")
                (Big.par (pump "fb" "rb") (pump "rw" "w"))))))

(* ---------- steps (reaction rules) ---------- *)

(* Move one reagent from [src] to [dst] through pump [p]. The shared link
   names in the pattern mean the move only happens if the vessels are
   actually plumbed together through that pump.
   Sites: 0 = rest of src, 1 = rest of dst. *)
let transfer name reagent src p dst =
  R.parse_react_unsafe ~name
    ~lhs:(Big.par (src (Big.par (leaf reagent) site)) (Big.par p (dst site)))
    ~rhs:(Big.par (src site) (Big.par p (dst (Big.par (leaf reagent) site))))
    ()
    (Some (Fun.of_list [ (0, 0); (1, 1) ]))

(* <Add reagent="A" vessel="reactor"/> *)
let add_a = transfer "Add A" "ReagentA" flask_a (pump "fa" "ra") reactor

(* <Add reagent="B" vessel="reactor"/> *)
let add_b = transfer "Add B" "ReagentB" flask_b (pump "fb" "rb") reactor

(* <Transfer from_vessel="reactor" to_vessel="waste"/>
   Moves everything in the reactor (site 0) into the waste vessel,
   keeping whatever the waste already held (site 1). *)
let drain =
  R.parse_react_unsafe ~name:"Drain reactor"
    ~lhs:(Big.par (reactor site) (Big.par (pump "rw" "w") (waste site)))
    ~rhs:
      (Big.par (reactor Big.one)
         (Big.par (pump "rw" "w") (waste (Big.merge 2))))
    ()
    (Some (Fun.of_list [ (0, 0); (1, 1) ]))

let procedure = [ ("Add A", add_a); ("Add B", add_b); ("Drain reactor", drain) ]

(* ---------- output ---------- *)

(* Write a standalone LaTeX/TikZ document for a bigraph. Assumes
   Tikz.big_to_tikz : Big.t -> string (a standalone .tex document).
   Compile with: pdflatex file.tex *)
let write_tikz file b =
  let oc = open_out file in
  output_string oc (Tikz.big_to_tikz b);
  close_out oc

(* ---------- run ---------- *)

let execute_procedure =
  List.iter
    (fun (n, r) -> Printf.printf "rule %s valid: %b\n" n (R.is_valid_react r))
    procedure;

  print_endline "\ninitial state:";
  print_endline (Big.show lab);

  let final =
    List.fold_left
      (fun state (name, rule) ->
        match state with
        | None -> None
        | Some s -> (
            match R.apply s [ rule ] with
            | Some s' ->
                Printf.printf "\nafter %s:\n%s\n" name (Big.show s');
                Some s'
            | None ->
                Printf.printf "\nstep %s is not executable here\n" name;
                None))
      (Some lab) procedure
  in

  (match final with
  | Some s ->
      let in_waste r =
        S.occurs ~target:s ~pattern:(waste (Big.par (leaf r) site))
      in
      Printf.printf "\nReagentA in waste: %b\nReagentB in waste: %b\n"
        (in_waste "ReagentA") (in_waste "ReagentB");
      let oc = open_out "final.dot" in
      Big.to_dot s "final" |> output_string oc;
      close_out oc;
      write_tikz "final.tex" s
  | None -> ());

  (* Flask A is empty after the first Add, so a second Add A can't fire. *)
  (match R.apply lab [ add_a ] with
  | Some s1 ->
      Printf.printf "second Add A enabled: %b\n" (R.apply s1 [ add_a ] <> None)
  | None -> ());

  let oc = open_out "initial.dot" in
  Big.to_dot lab "initial" |> output_string oc;
  close_out oc;
  write_tikz "initial.tex" lab
