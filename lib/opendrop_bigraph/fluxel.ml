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


let fluxel   = Ctrl.make "Fluxel"   0
let active   = Ctrl.make "Active"   0
let inactive = Ctrl.make "Inactive" 0
let unheated = Ctrl.make "Unheated" 0
let droplet  = Ctrl.make "Droplet"  0

(* Heated with a concrete temperature, e.g. Heated(65.) -- used in states
   and on the right-hand side of rules. *)
let heated temp = Ctrl.make "Heated" ~params:[ Ctrl.Val (Expr.Float temp) ] 0

(* Heated at any temperature -- used on the left-hand side of rules.
   A Cons parameter in a pattern matches any value satisfying the
   constraint; Expr.Any accepts every value. *)
let heated_any = Ctrl.make "Heated" ~params:[ Ctrl.Cons (None, Expr.Any) ] 0


let ion  c = Big.ion  Face.empty c           (* node with a hole inside *)
let atom c = Big.atom Face.empty c           (* node with nothing inside *)

(* ------------------------------------------------------------------ *)
(* States                                                             *)
(* ------------------------------------------------------------------ *)

(* heat = None -> Unheated;  heat = Some 65.0 -> Heated(65.) *)
let make_fluxel ~is_active ~heat ~has_droplet =
  let power = atom (if is_active then active else inactive) in
  let temp  = atom (match heat with Some t -> heated t | None -> unheated) in
  let parts =
    [ power; temp ] @ (if has_droplet then [ Big.nest (ion droplet) Big.one ] else [])
  in
  Big.nest (ion fluxel) (List.fold_left Big.par Big.one parts)

(* ------------------------------------------------------------------ *)
(* Rules                                                              *)
(* ------------------------------------------------------------------ *)

module S = Solver.Make_SAT (Solver.MC)
module R = Brs.Make (S)

(* Every rule here rewrites one marker atom into another. Atoms have no
   sites, so there is nothing to carry over: the instantiation map is None.
   The rest of the fluxel (the other marker, any droplet) is untouched
   because it is outside the matched part. *)
let swap ~name ~lhs ~rhs =
  R.parse_react_unsafe ~name ~lhs:(atom lhs) ~rhs:(atom rhs) () None

(* Electrode on / off *)
let activate   = swap ~name:"activate"   ~lhs:inactive ~rhs:active
let deactivate = swap ~name:"deactivate" ~lhs:active   ~rhs:inactive

(* Heater on at a given temperature (only from Unheated) *)
let heat_on temp =
  swap ~name:(Printf.sprintf "heat_on_%.0f" temp) ~lhs:unheated ~rhs:(heated temp)

(* Heater off, whatever the current temperature *)
let heat_off = swap ~name:"heat_off" ~lhs:heated_any ~rhs:unheated

(* Change temperature while heating, whatever the current temperature *)
let set_temp temp =
  swap ~name:(Printf.sprintf "set_temp_%.0f" temp) ~lhs:heated_any ~rhs:(heated temp)

(* ------------------------------------------------------------------ *)
(* Demo                                                               *)
(* ------------------------------------------------------------------ *)

let run_example =
  List.iter
    (fun (n, r) -> Printf.printf "%s valid: %b\n" n (R.is_valid_react r))
    [ ("activate", activate); ("deactivate", deactivate); ("heat_on 65", heat_on 65.0);
      ("heat_off", heat_off); ("set_temp 95", set_temp 95.0) ];

  (* Start: off, unheated, with a droplet. Apply rules one at a time. *)
  let s0 = make_fluxel ~is_active:false ~heat:None ~has_droplet:true in
  let step label rule state =
    match R.apply state [ rule ] with
    | Some s' -> Printf.printf "\n--- after %s ---\n%s\n" label (Big.show s'); s'
    | None    -> Printf.printf "\n--- %s: no match ---\n" label; state
  in
  Printf.printf "\n--- start ---\n%s\n" (Big.show s0);
  s0
  |> step "activate"     activate
  |> step "activate"     activate        (* no match: already active *)
  |> step "heat_on 65"   (heat_on 65.0)
  |> step "set_temp 95"  (set_temp 95.0)
  |> step "heat_off"     heat_off
  |> step "deactivate"   deactivate
  |> ignore
