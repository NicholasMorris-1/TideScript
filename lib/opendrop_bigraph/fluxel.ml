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


(*Model of a single fluxel. We want to capture: if it is activated, if it contains a droplet, *)
(*if it is heated, if so what temp,*)

let board    = Ctrl.make "Board"    0
let heatzone = Ctrl.make "HeatZone" 0
let fluxel   = Ctrl.make "Fluxel"   4      (* ports: up, right, down, left *)

(* State markers *)
let active   = Ctrl.make "Active"   0
let inactive = Ctrl.make "Inactive" 0
let unheated = Ctrl.make "Unheated" 0
let droplet  = Ctrl.make "Droplet"  0

(* Heated(t) with a concrete temperature: for states and rule right-hand sides *)
let heated temp = Ctrl.make "Heated" ~params:[ Ctrl.Val (Expr.Float temp) ] 0

(* Heated at any temperature: for rule left-hand sides *)
let heated_any = Ctrl.make "Heated" ~params:[ Ctrl.Cons (None, Expr.Any) ] 0

let ion  c = Big.ion  Face.empty c
let atom c = Big.atom Face.empty c

(* Put bigraphs side by side in one region (merge product) *)
let par_all = function [] -> Big.one | b :: bs -> List.fold_left Big.par b bs

(* Put bigraphs side by side in separate regions (parallel product) *)
let ppar_all bs = List.fold_left Big.ppar Big.id_eps bs

(* ------------------------------------------------------------------ *)
(* Fluxel state (fills one site)                                      *)
(* ------------------------------------------------------------------ *)

type state = { is_active : bool; heat : float option; has_droplet : bool }

let idle = { is_active = false; heat = None; has_droplet = false }

let state_big { is_active; heat; has_droplet } =
  par_all
    ([ atom (if is_active then active else inactive);
       atom (match heat with Some t -> heated t | None -> unheated) ]
    @ (if has_droplet then [ Big.nest (ion droplet) Big.one ] else []))

(* ------------------------------------------------------------------ *)
(* Grid (fluxel sites, linked to neighbours)                          *)
(* ------------------------------------------------------------------ *)

(* Link names for fluxel (r, c), in port order up, right, down, left.
   A link shared by two fluxels connects them:
     h_r_c  joins (r, c) and (r, c+1)
     v_r_c  joins (r, c) and (r+1, c)
   Ports on the board's edge get a private stub name (n_/e_/s_/w_). *)
let link_names ~rows ~cols (r, c) =
  let h r c = Printf.sprintf "h_%d_%d" r c
  and v r c = Printf.sprintf "v_%d_%d" r c
  and stub d = Printf.sprintf "%s_%d_%d" d r c in
  [ (if r > 0        then v (r - 1) c else stub "n");
    (if c < cols - 1 then h r c       else stub "e");
    (if r < rows - 1 then v r c       else stub "s");
    (if c > 0        then h r (c - 1) else stub "w") ]

(* One fluxel: a Fluxel ion (so it has a site) with its four links *)
let fluxel_site ~rows ~cols pos = Big.ion (Face.make (link_names ~rows ~cols pos)) fluxel

(* Build a rows x cols grid. [zones] lists the top-left corner of each
   2x2 heated zone (they must fit in the grid and not overlap).

   Returns the bigraph and the cell order of its sites: site i belongs
   to the i-th cell of that list. All link names are closed, so the
   picture shows plain edges between neighbouring fluxels. *)
let grid ~rows ~cols ~zones =
  let cells = List.concat (List.init rows (fun r -> List.init cols (fun c -> (r, c)))) in
  let zone_cells (zr, zc) = [ (zr, zc); (zr, zc + 1); (zr + 1, zc); (zr + 1, zc + 1) ] in
  let zoned = List.concat_map zone_cells zones in
  let loose = List.filter (fun p -> not (List.mem p zoned)) cells in
  let fl = fluxel_site ~rows ~cols in
  let zone_bigs =
    List.map (fun z -> Big.nest (ion heatzone) (par_all (List.map fl (zone_cells z)))) zones
  in
  let body = Big.nest (ion board) (par_all (zone_bigs @ List.map fl loose)) in
  let names = List.concat_map (link_names ~rows ~cols) cells |> List.sort_uniq compare in
  (Big.close (Face.make names) body, zoned @ loose)

(* Plug a state into every site. [state_of] gives the state for a cell. *)
let fill (g, order) state_of = Big.comp g (ppar_all (List.map (fun p -> state_big (state_of p)) order))

(* ------------------------------------------------------------------ *)
(* Rules (each swaps one marker atom; the rest of the fluxel and its   *)
(* links are outside the match and stay untouched)                     *)
(* ------------------------------------------------------------------ *)

module S = Solver.Make_SAT (Solver.MC)
module R = Brs.Make (S)

let swap ~name ~lhs ~rhs = R.parse_react_unsafe ~name ~lhs:(atom lhs) ~rhs:(atom rhs) () None

let activate   = swap ~name:"activate"   ~lhs:inactive ~rhs:active
let deactivate = swap ~name:"deactivate" ~lhs:active   ~rhs:inactive
let heat_on t  = swap ~name:(Printf.sprintf "heat_on_%.0f" t) ~lhs:unheated ~rhs:(heated t)
let heat_off   = swap ~name:"heat_off"   ~lhs:heated_any ~rhs:unheated
let set_temp t = swap ~name:(Printf.sprintf "set_temp_%.0f" t) ~lhs:heated_any ~rhs:(heated t)

(* ------------------------------------------------------------------ *)
(* Output                                                             *)
(* ------------------------------------------------------------------ *)

let write_dot file b =
  let oc = open_out file in
  output_string oc (Big.to_dot b "board");
  close_out oc;
  Printf.printf "wrote %s\n" file

let run_example =
  (* A 3x4 board with one heated zone in the top-left corner *)
  let g = grid ~rows:3 ~cols:4 ~zones:[ (0, 0) ] in

  (* 1. Abstract: fluxel sites and their links, states left as holes *)
  write_dot "grid_abstract.dot" (fst g);

  (* 2. Concrete: a droplet on a heated pad, its right-hand neighbour active *)
  let board_state =
    fill g (function
      | (0, 0) -> { idle with heat = Some 65.0; has_droplet = true }
      | (0, 1) -> { idle with heat = Some 65.0; is_active = true }
      | _      -> idle)
  in
  write_dot "grid_state.dot" board_state;

  List.iter
    (fun (n, r) -> Printf.printf "%s valid: %b\n" n (R.is_valid_react r))
    [ ("activate", activate); ("deactivate", deactivate); ("heat_on 65", heat_on 65.0);
      ("heat_off", heat_off); ("set_temp 95", set_temp 95.0) ]
