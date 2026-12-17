(* Reading the TideScript IR onto an OpenDrop board.

   This is the OpenDrop end of the compiler: it takes the IR that the
   front end emits as JSON ([Ir.of_file]) and builds the bigraphical
   reactive system that models running it.

   It is being written a piece at a time.

   A declared solution ("solution sol_x = [pep_a(2.0 mM)] in [dmf]") is
   not an operation; it is a statement about what the board starts with.
   On OpenDrop a reagent can only enter the array through a dispensing
   unit, so each declared solution needs a reservoir of its own, filled
   with droplets of that reagent. The board has four units, which is the
   hard limit on how many reagents a program can use.

   A solution made by mixing two others: each parent dispenses a droplet,
   both droplets travel to the same cell, and there they merge. The IR's
   [load] steps do the dispensing and its [mix] steps the rest; where the
   two droplets meet is this module's choice, since the IR says nothing
   about the board.

   changeTemp switches a heater on and routes the droplet onto its zone --
   the zone it is already on, if any, otherwise the first with a free
   cell. The heater goes on first, so the droplet never waits on a cold
   cell.

   Agitation and waiting. The OpenDrop has no agitator: neither the V4
   firmware (OpenDropV42.ino) nor OpenDropController has a mixing,
   shaking or shuttling routine, and the two magnets the firmware drives
   (set_Magnet) are for magnetic beads, not for stirring a droplet. On a
   digital-microfluidics board a droplet is agitated the only way it can
   be, by moving it: energising the electrode under it and the one beside
   it in turn, so the droplet travels back and forth and its contents are
   sheared. So [agitate] becomes a shuttle between the droplet's cell and
   a neighbour, and [wait] says how long to keep it up. A droplet on a
   heat zone shuttles within that zone, so it does not cool down.

   Real durations cannot be expanded into frames. OpenDropController
   steps its dispensing frames 500 ms apart (Dispense.java, "delay(500 *
   i, ...)"), so one cycle -- out and back, two frames -- is about a
   second, and "wait for 3 hours" would be ten thousand cycles and twice
   as many states. This BRS answers questions about reachability and
   interference, not about wall-clock time, so a wait is modelled by a
   bounded number of cycles ([?cycles]) and the hours it stands for are
   reported separately ([timing]). Modelling duration itself wants rates,
   which means [Sbrs], not more frames. *)

open Fluxel

exception Read_error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Read_error s)) fmt

(* Which dispensing unit holds which reagent: the program's reagents, in
   the order it declares them, one per unit. *)
let reservoirs ?(layout = Board.opendrop) (p : Ir.program) : (string * string) list =
  let units = List.map (fun (d : Board.dispenser) -> d.name) layout.dispensers in
  let reagents = List.map (fun (r : Ir.reagent) -> r.rg_id) p.reagents in
  let have = List.length units and want = List.length reagents in
  if want > have then
    fail
      "this program declares %d reagents (%s) but the board has only %d dispensing units: \
       a reagent can only reach the array through one of them"
      want (String.concat ", " reagents) have;
  List.mapi (fun i r -> (List.nth units i, r)) reagents

(* The board a program starts on: every electrode off, every heater off,
   no droplets on the array, and a full reservoir for each reagent. *)
let board ?(layout = Board.opendrop) (p : Ir.program) : Big.t =
  Board.fill (Board.build ~reagents:(reservoirs ~layout p) layout) (fun _ -> idle)

(* ------------------------------------------------------------------ *)
(* Where droplets meet                                                *)
(* ------------------------------------------------------------------ *)

(* Mixing needs a cell the droplets can reach and a free cell beside it to
   shuttle into. Any cell on the open array will do, so prefer the middle:
   it is clear of the dispensing units in the edge columns, of their
   landing pads, and of the heat zones, and routes to it are short.
   Cells are tried from the centre outwards, so a program's mixes stay
   near each other and leave the edges free. *)
let mix_sites (l : Board.layout) : (int * int) list =
  let wells = List.concat_map (fun (d : Board.dispenser) -> d.well) l.dispensers in
  let pads = List.map Board.landing l.dispensers in
  let zones = List.concat_map Board.zone_cells l.zones in
  let centre = ((l.rows - 1) / 2, (l.cols - 1) / 2) in
  let distance (r, c) = abs (r - fst centre) + abs (c - snd centre) in
  List.init l.rows (fun r -> List.init l.cols (fun c -> (r, c)))
  |> List.concat
  |> List.filter (fun p ->
         (not (List.mem p wells)) && (not (List.mem p pads)) && not (List.mem p zones))
  |> List.sort (fun p q -> compare (distance p, p) (distance q, q))

(* ------------------------------------------------------------------ *)
(* Steps to operations                                                *)
(* ------------------------------------------------------------------ *)

(* The reader tracks where it has put each droplet, so it can pick a free
   cell to mix in. The compiler ([Experiment.compile]) tracks this too and
   is the one that checks it; this is only to choose sensibly. *)
type placement = { mutable at : (string * (int * int)) list }

(* Seconds a frame takes on the hardware: OpenDropController spaces its
   dispensing frames 500 ms apart (Dispense.java). Used only to say what
   a modelled shuttle stands for in real time. *)
let frame_seconds = 0.5

(* Out and back: two moves, so two frames *)
let cycle_seconds = 2. *. frame_seconds

let experiment ?(layout = Board.opendrop) ?(cycles = 2) (p : Ir.program) : Experiment.t =
  let assignment = reservoirs ~layout p in
  let units = layout.dispensers in
  let sites = mix_sites layout in
  let drops = { at = [] } in
  let place name q = drops.at <- (name, q) :: List.remove_assoc name drops.at in
  let remove name = drops.at <- List.remove_assoc name drops.at in
  let occupied q = List.exists (fun (_, q') -> q' = q) drops.at in
  let neighbours (r, c) = [ (r, c + 1); (r, c - 1); (r + 1, c); (r - 1, c) ] in
  let in_grid (r, c) = r >= 0 && r < layout.rows && c >= 0 && c < layout.cols in
  let wells = List.concat_map (fun (d : Board.dispenser) -> d.well) layout.dispensers in
  (* [Experiment]'s mix shuttles the merged droplet into a neighbouring
     cell and back, so the site needs one that is free and on the open
     array *)
  let shuttle_room q =
    List.exists (fun n -> in_grid n && (not (occupied n)) && not (List.mem n wells)) (neighbours q)
  in
  (* Droplets travel column first, then row ([Experiment.route]), and the
     compiler rejects a route that runs into another droplet. So a meeting
     cell is only usable if both parents can get there: with two mixes the
     first product is parked on the board and the straight route to the
     obvious second site may well cross it. *)
  let reachable_from names q =
    List.for_all
      (fun name ->
        let from = List.assoc name drops.at in
        List.for_all
          (fun cell ->
            match List.find_opt (fun (_, p) -> p = cell) drops.at with
            | Some (other, _) -> List.mem other names
            | None -> true)
          (Experiment.route from q))
      names
  in
  let site_for into parents =
    match
      List.find_opt
        (fun q -> (not (occupied q)) && shuttle_room q && reachable_from parents q)
        sites
    with
    | Some q -> q
    | None ->
        fail "mix %s: no free cell left that both %s can reach without crossing another droplet"
          into (String.concat " and " parents)
  in
  let unit_holding reagent =
    match List.find_opt (fun (_, r) -> r = reagent) assignment with
    | Some (name, _) -> List.find (fun (d : Board.dispenser) -> d.name = name) units
    | None ->
        fail "%s has to be dispensed, but no reservoir holds it: only a declared solution can be"
          reagent
  in
  (* A heat zone is 2x2 cells with a heater under them. Heating a droplet
     means putting it on one of those cells and switching the heater on;
     the zone it is already on, if it is on one, otherwise a zone with a
     free cell. The heater is switched on first, so the droplet never
     waits on a cold cell. *)
  let zone_of q = List.find_opt (fun z -> List.mem q (Board.zone_cells z)) layout.zones in
  let zone_for name =
    match List.assoc_opt name drops.at with
    | None -> fail "changeTemp %s: it is not on the board" name
    | Some q -> (
        match zone_of q with
        | Some z -> (z, q) (* already on a heat zone *)
        | None -> (
            let free_cell z = List.find_opt (fun c -> not (occupied c)) (Board.zone_cells z) in
            match List.find_map (fun z -> Option.map (fun c -> (z, c)) (free_cell z)) layout.zones with
            | Some zc -> zc
            | None ->
                fail "changeTemp %s: every heat zone is occupied, so there is nowhere to heat it"
                  name))
  in
  (* Where a droplet shuttles to: a free neighbour, and if it is being
     heated, one in the same zone so it stays on the heater. *)
  let shuttle_cell name q =
    let free n = in_grid n && (not (occupied n)) && not (List.mem n wells) in
    let within_zone =
      match zone_of q with
      | Some z -> List.filter (fun n -> List.mem n (Board.zone_cells z)) (neighbours q)
      | None -> []
    in
    match List.find_opt free (within_zone @ neighbours q) with
    | Some n -> n
    | None -> fail "agitate %s: no free cell next to %s to shuttle into" name (Experiment.show q)
  in
  (* Which droplets are being shaken *)
  let agitating = ref [] in
  let ops = ref [] in
  let add o = ops := o :: !ops in
  let dispense sample source =
    let d = unit_holding source in
    add (Experiment.dispense ~from:d sample);
    place sample (Board.landing d)
  in
  (* Merging consumes a droplet, but not the solution it came from: a
     program may mix from the same stock twice ("sol_z = mix sol_x + sol_y"
     and then another mix of sol_x). The IR loads a reagent once, because
     a sample is a value there; on the board the droplet is gone, so the
     reservoir dispenses another. *)
  let ensure name =
    if not (List.mem_assoc name drops.at) then
      if List.mem_assoc name (List.map (fun (u, r) -> (r, u)) assignment) then dispense name name
      else fail "no droplet called %s, and no reservoir holds it" name
  in
  let step = function
    | Ir.Load { sample; source } -> dispense sample source
    | Ir.Mix_into { into; inputs; volume = _ } -> (
        match inputs with
        | [ (a, _); (b, _) ] ->
            ensure a;
            ensure b;
            let site = site_for into [ a; b ] in
            (* the droplets meet at [site]: a goes there, then b is drawn
               onto it and the two merge *)
            add (Experiment.move a site);
            place a site;
            add (Experiment.mix a b ~into);
            remove a;
            remove b;
            place into site
        | _ ->
            fail "mix %s takes two solutions on this board, but the program mixes %d" into
              (List.length inputs))
    (* A protocol's result under the caller's name: the same droplet *)
    | Ir.Alias { sample; source } -> (
        match List.assoc_opt source drops.at with
        | Some q ->
            remove source;
            place sample q
        | None -> fail "%s is named after %s, which is not on the board" sample source)
    | Ir.Set_temperature { subject = Ir.Sample name; celsius } ->
        let zone, cell = zone_for name in
        add (Experiment.heat zone celsius);
        if List.assoc_opt name drops.at <> Some cell then (
          add (Experiment.move name cell);
          place name cell)
    (* Agitation is not an electrode state, it is movement, so switching
       it on emits nothing: the waiting is what produces the shuttling. *)
    | Ir.Set_agitation { subject = Ir.Sample name; on } ->
        if not (List.mem_assoc name drops.at) then
          fail "agitate %s: it is not on the board" name;
        agitating :=
          (if on then name :: List.filter (( <> ) name) !agitating
           else List.filter (( <> ) name) !agitating)
    | Ir.Hold { hours } ->
        (* Only what is being shaken does anything while the program waits *)
        List.iter
          (fun name ->
            let home = List.assoc name drops.at in
            let out = shuttle_cell name home in
            for _ = 1 to cycles do
              add (Experiment.move name out);
              add (Experiment.move name home)
            done)
          (List.rev !agitating);
        ignore hours
    | Ir.Output _ -> ()
    | other ->
        fail "%s is not implemented for OpenDrop yet"
          (match other with
          | Ir.Combine_into _ -> "combine"
          | Ir.Transfer _ -> "transfer (add ... to a vessel)"
          | Ir.Dispense_sample _ -> "dispense"
          | Ir.Drain_vessel _ -> "drain"
          | Ir.Set_temperature _ -> "changeTemp on a vessel"
          | Ir.Set_agitation _ -> "agitate on a vessel"
          | _ -> "this step")
  in
  List.iter step p.steps;
  List.concat (List.rev !ops)

(* The whole thing: a program as a bigraphical reactive system *)
let brs ?(layout = Board.opendrop) ?(cycles = 2) (p : Ir.program) : Experiment.brs =
  Experiment.compile ~layout ~reagents:(reservoirs ~layout p) (experiment ~layout ~cycles p)

(* ------------------------------------------------------------------ *)
(* What the model leaves out                                          *)
(* ------------------------------------------------------------------ *)

(* Each wait the program asks for, and what is being shaken through it *)
type wait = { hours : int; agitated : string list }

let waits (p : Ir.program) : wait list =
  let agitating = ref [] in
  List.filter_map
    (function
      | Ir.Set_agitation { subject = Ir.Sample name; on } ->
          agitating :=
            (if on then name :: List.filter (( <> ) name) !agitating
             else List.filter (( <> ) name) !agitating);
          None
      | Ir.Hold { hours } -> Some { hours; agitated = List.rev !agitating }
      | _ -> None)
    p.steps

(* A wait is modelled by a fixed number of shuttle cycles, not by its
   real length. This says, for each one, what the program asked for and
   what the BRS actually contains, so the gap is never silent. *)
let timing ?(cycles = 2) (p : Ir.program) : string list =
  List.map
    (fun w ->
      let asked = float_of_int w.hours *. 3600. in
      match w.agitated with
      | [] ->
          Printf.sprintf "wait %d h: nothing is being agitated, so the model has no frames for it"
            w.hours
      | names ->
          Printf.sprintf
            "wait %d h (%.0f s) agitating %s: modelled as %d shuttle cycles, %.0f s of board time"
            w.hours asked (String.concat ", " names) cycles
            (float_of_int cycles *. cycle_seconds))
    (waits p)

(* What ended up where, for a report or a diagram caption *)
let describe ?(layout = Board.opendrop) (p : Ir.program) : string =
  match reservoirs ~layout p with
  | [] -> "no reagents"
  | rs ->
      String.concat ", " (List.map (fun (unit, reagent) -> Printf.sprintf "%s in %s" reagent unit) rs)
