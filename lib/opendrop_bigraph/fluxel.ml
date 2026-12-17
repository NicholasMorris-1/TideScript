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
module Expr = Bigraph__Expr
module Place = Bigraph__Place
module Link = Bigraph__Link
module Nodes = Bigraph__Nodes
module Ports = Bigraph__Ports


(* OpenDrop fluxels: controls, per-fluxel state, and rewrite rules.
   Boards (grids, heat zones, dispensing units) are built in Board;
   presentable Graphviz output is in Render.

   Each Fluxel holds its state:

     Fluxel(row, col)
     ├ Active | Inactive          exactly one: electrode on or off
     ├ Heated(t) | Unheated       exactly one: heater on at t °C, or off
     └ Droplet                    optional *)

(* ------------------------------------------------------------------ *)
(* Controls                                                           *)
(* ------------------------------------------------------------------ *)

(* Structure *)
let board     = Ctrl.make "Board"     0
let heatzone  = Ctrl.make "HeatZone"  0
let dispenser = Ctrl.make "Dispenser" 0

(* Positioned nodes carry their grid coordinates as parameters, e.g.
   Fluxel(3, 4). The coordinates are what Render uses to lay the board
   out, and they survive rewriting (node numbers do not). Fluxels in a
   dispensing unit sit outside the 0..rows-1 / 0..cols-1 range, e.g.
   Fluxel(1, -2) is two pads to the left of the board's column 0. *)
let pos_params r c = [ Ctrl.Val (Expr.Int r); Ctrl.Val (Expr.Int c) ]
let any_param      = Ctrl.Cons (None, Expr.Any)

let fluxel_at    r c = Ctrl.make "Fluxel"    ~params:(pos_params r c) 4  (* ports: up, right, down, left *)
let reservoir_at r c = Ctrl.make "Reservoir" ~params:(pos_params r c) 1  (* port: the fluxel it feeds *)

(* For rule left-hand sides: a fluxel / reservoir anywhere on the board *)
let fluxel_any    = Ctrl.make "Fluxel"    ~params:[ any_param; any_param ] 4
let reservoir_any = Ctrl.make "Reservoir" ~params:[ any_param; any_param ] 1

(* State markers *)
let active   = Ctrl.make "Active"   0
let inactive = Ctrl.make "Inactive" 0
let unheated = Ctrl.make "Unheated" 0
let droplet  = Ctrl.make "Droplet"  0

(* Heated(t) with a concrete temperature: for states and rule right-hand sides *)
let heated temp = Ctrl.make "Heated" ~params:[ Ctrl.Val (Expr.Float temp) ] 0

(* Heated at any temperature: for rule left-hand sides *)
let heated_any = Ctrl.make "Heated" ~params:[ any_param ] 0

let ion  c = Big.ion  Face.empty c
let atom c = Big.atom Face.empty c

(* Put bigraphs side by side in one region (merge product) *)
let par_all = function [] -> Big.one | b :: bs -> List.fold_left Big.par b bs

(* Put bigraphs side by side in separate regions (parallel product) *)
let ppar_all bs = List.fold_left Big.ppar Big.id_eps bs

(* What a droplet carries, e.g. Reagent("A"). Merging droplets pools
   their reagents; splitting copies them into both halves. *)
let reagent name = Ctrl.make "Reagent" ~params:[ Ctrl.Val (Expr.Str name) ] 0

(* Program counter of an experiment: Step(k) means frame k runs next *)
let step k = Ctrl.make "Step" ~params:[ Ctrl.Val (Expr.Int k) ] 0

(* A droplet with nothing in it yet *)
let droplet_big = Big.nest (ion droplet) Big.one

(* A droplet of one reagent *)
let droplet_of name = Big.nest (ion droplet) (atom (reagent name))

(* ------------------------------------------------------------------ *)
(* Fluxel state (fills one fluxel site)                               *)
(* ------------------------------------------------------------------ *)

type state = { is_active : bool; heat : float option; has_droplet : bool }

let idle = { is_active = false; heat = None; has_droplet = false }

let state_big { is_active; heat; has_droplet } =
  par_all
    ([ atom (if is_active then active else inactive);
       atom (match heat with Some t -> heated t | None -> unheated) ]
    @ (if has_droplet then [ droplet_big ] else []))

(* ------------------------------------------------------------------ *)
(* Rules (each swaps one marker atom; the rest of the fluxel and its   *)
(* links are outside the match and stay untouched)                     *)
(* ------------------------------------------------------------------ *)

module S = Solver.Make_SAT (Solver.MC)
module R = Brs.Make (S)

(* Switch the matcher to the SAT path. Without this the default path is
   used, which compares control parameters exactly, so patterns such as
   Heated(any) never match a concrete Heated(95.). *)
let () = R.select_path ()

let swap ~name ~lhs ~rhs = R.parse_react_unsafe ~name ~lhs:(atom lhs) ~rhs:(atom rhs) () None

let activate   = swap ~name:"activate"   ~lhs:inactive ~rhs:active
let deactivate = swap ~name:"deactivate" ~lhs:active   ~rhs:inactive
let heat_on t  = swap ~name:(Printf.sprintf "heat_on_%.0f" t) ~lhs:unheated ~rhs:(heated t)
let heat_off   = swap ~name:"heat_off"   ~lhs:heated_any ~rhs:unheated
let set_temp t = swap ~name:(Printf.sprintf "set_temp_%.0f" t) ~lhs:heated_any ~rhs:(heated t)
