(* OpenDrop boards: a grid of fluxels, 2x2 heat zones and dispensing
   units, as one bigraph.

     Board
     ├ HeatZone                      four fluxels
     │ └ Fluxel(r,c) ×4
     ├ Dispenser                     a dispensing unit
     │ ├ Reservoir(r,c)              holds n Droplets (8 by default)
     │ │ └ Droplet ×n
     │ └ Fluxel(r,c) ×4              the unit's four fluxels (part of the grid)
     └ Fluxel(r,c) ...               all other board fluxels

   Coordinates are (row, col). The OpenDrop controller uses (x, y) =
   (col, row); [xy] converts, so data copied from it reads the same.

   Links join orthogonally neighbouring fluxels; a reservoir (drawn just
   outside the grid) is linked to the fluxel it feeds. Every Fluxel has a
   site that a state (Fluxel.state) is plugged into with [fill]. *)

open Fluxel

let xy x y = (y, x)

(* A dispensing unit. [toggles] is the activation sequence: frame k lists
   the fluxels whose electrode is toggled at step k, starting from all of
   them off. It may include one fluxel outside [well]: the landing pad on
   the main array that the new droplet ends up on. *)
type dispenser = {
  name : string;
  well : (int * int) list;            (* the unit's four fluxels *)
  reservoir : int * int;              (* where the reservoir is drawn, outside the grid *)
  toggles : (int * int) list list;
}

(* The fluxel the reservoir feeds: the first one switched on *)
let feeds d = List.hd (List.hd d.toggles)

(* The landing pad: the fluxel in the sequence that is not part of the unit *)
let landing d =
  match List.sort_uniq compare (List.filter (fun p -> not (List.mem p d.well)) (List.concat d.toggles)) with
  | [ p ] -> p
  | _ -> invalid_arg ("Board: dispenser " ^ d.name ^ " needs exactly one landing fluxel")

(* Which fluxels are on after each frame *)
let frames d =
  let toggle on t =
    List.filter (fun p -> not (List.mem p t)) on @ List.filter (fun p -> not (List.mem p on)) t
    |> List.sort compare
  in
  List.rev (snd (List.fold_left (fun (on, acc) t -> let on' = toggle on t in (on', on' :: acc)) ([], []) d.toggles))

(* The four OpenDrop dispensing units, ported from Dispense.java in
   OpenDropController (TOP_LEFT_BLUEPRINT and the blueprints derived from
   it, including its hand corrections to frame 3). Coordinates are (x, y)
   as in that file. *)
let top_left = {
  name = "top_left";
  well = [ xy 0 0; xy 0 1; xy 0 2; xy 0 3 ];
  reservoir = xy (-1) 0;
  toggles = [ [ xy 0 0 ];
              [ xy 0 1 ];
              [ xy 0 0; xy 0 2; xy 0 3 ];
              [ xy 0 2; xy 1 1; xy 0 1 ];
              [ xy 0 3; xy 0 0; xy 0 1 ];
              [ xy 0 1 ] ];
}

let bottom_left = {
  name = "bottom_left";
  well = [ xy 0 4; xy 0 5; xy 0 6; xy 0 7 ];
  reservoir = xy (-1) 4;
  toggles = [ [ xy 0 4 ];
              [ xy 0 5 ];
              [ xy 0 4; xy 0 6; xy 0 7 ];
              [ xy 0 6; xy 0 5; xy 1 6 ];
              [ xy 0 7; xy 0 4; xy 0 5 ];
              [ xy 0 5 ] ];
}

let top_right = {
  name = "top_right";
  well = [ xy 15 0; xy 15 1; xy 15 2; xy 15 3 ];
  reservoir = xy 16 0;
  toggles = [ [ xy 15 0 ];
              [ xy 15 1 ];
              [ xy 15 0; xy 15 2; xy 15 3 ];
              [ xy 15 2; xy 15 1; xy 14 1 ];
              [ xy 15 3; xy 15 0; xy 15 1 ];
              [ xy 15 1 ] ];
}

let bottom_right = {
  name = "bottom_right";
  well = [ xy 15 4; xy 15 5; xy 15 6; xy 15 7 ];
  reservoir = xy 16 4;
  toggles = [ [ xy 15 4 ];
              [ xy 15 5 ];
              [ xy 15 4; xy 15 6; xy 15 7 ];
              [ xy 15 6; xy 15 5; xy 14 6 ];
              [ xy 15 7; xy 15 4; xy 15 5 ];
              [ xy 15 5 ] ];
}

type layout = {
  rows : int;
  cols : int;
  zones : (int * int) list;          (* top-left corner (row, col) of each 2x2 heat zone *)
  dispensers : dispenser list;
  reservoir_droplets : int;          (* droplets in each reservoir at the start *)
}

(* The OpenDrop example: an 8 x 16 electrode array with a dispensing unit
   in each corner column. The heat zone positions are placeholders:
   change them to match your cartridge. *)
let opendrop = {
  rows = 8;
  cols = 16;
  zones = [ (3, 4); (3, 10) ];
  dispensers = [ top_left; bottom_left; top_right; bottom_right ];
  reservoir_droplets = 8;
}

(* Port order of a Fluxel: up, right, down, left *)
let directions = [ (-1, 0); (0, 1); (1, 0); (0, -1) ]

let ( ++ ) (r, c) (dr, dc) = (r + dr, c + dc)

let zone_cells (zr, zc) = [ (zr, zc); (zr, zc + 1); (zr + 1, zc); (zr + 1, zc + 1) ]

(* Link names. Names must match ^[a-z][a-zA-Z0-9_']*$, so negative
   coordinates are written with an "m": (1, -2) -> r1cm2. *)
let enc n = if n < 0 then "m" ^ string_of_int (-n) else string_of_int n
let cell_id (r, c) = Printf.sprintf "r%sc%s" (enc r) (enc c)

let link_name p q =
  let a, b = if compare p q <= 0 then (p, q) else (q, p) in
  Printf.sprintf "l_%s_%s" (cell_id a) (cell_id b)

(* A port with nothing next to it gets a private name (a one-port edge) *)
let stub_name p i = Printf.sprintf "x_%s_%d" (cell_id p) i

let validate l =
  let in_grid (r, c) = r >= 0 && r < l.rows && c >= 0 && c < l.cols in
  let zoned = List.concat_map zone_cells l.zones in
  let welled = List.concat_map (fun d -> d.well) l.dispensers in
  let distinct xs = List.length (List.sort_uniq compare xs) = List.length xs in
  if not (List.for_all in_grid zoned) then invalid_arg "Board: heat zone outside the grid";
  if not (List.for_all in_grid welled) then invalid_arg "Board: dispenser fluxel outside the grid";
  if not (distinct (zoned @ welled)) then invalid_arg "Board: heat zones / dispensers overlap";
  List.iter
    (fun d ->
      ignore (landing d);
      if in_grid d.reservoir then invalid_arg ("Board: reservoir of " ^ d.name ^ " must sit outside the grid");
      if not (List.exists (fun dir -> d.reservoir ++ dir = feeds d) directions) then
        invalid_arg ("Board: reservoir of " ^ d.name ^ " must be next to the fluxel it feeds"))
    l.dispensers

(* Build the board. Returns the bigraph and the cell of each site, in
   site order: site i belongs to the i-th cell of the list. All link
   names are closed. [reagents] gives the reagent in each dispenser's
   reservoir, by dispenser name; reservoirs not listed hold plain
   droplets. *)
let build ?(reagents = []) l =
  validate l;
  let grid_cells = List.concat (List.init l.rows (fun r -> List.init l.cols (fun c -> (r, c)))) in
  let is_fluxel (r, c) = r >= 0 && r < l.rows && c >= 0 && c < l.cols in
  (* (reservoir, the fluxel it feeds) *)
  let reservoirs = List.map (fun d -> (d.reservoir, feeds d)) l.dispensers in
  let fluxel_names p =
    List.mapi
      (fun i d ->
        let q = p ++ d in
        if is_fluxel q || List.mem (q, p) reservoirs then link_name p q else stub_name p i)
      directions
  in
  let fluxel_node ((r, c) as p) = Big.ion (Face.make (fluxel_names p)) (fluxel_at r c) in
  let reservoir_node d =
    let ((r, c) as p) = d.reservoir in
    let one () = match List.assoc_opt d.name reagents with Some n -> droplet_of n | None -> droplet_big in
    Big.nest
      (Big.ion (Face.make [ link_name p (feeds d) ]) (reservoir_at r c))
      (par_all (List.init l.reservoir_droplets (fun _ -> one ())))
  in
  let zoned = List.concat_map zone_cells l.zones in
  let welled = List.concat_map (fun d -> d.well) l.dispensers in
  let loose = List.filter (fun p -> not (List.mem p zoned || List.mem p welled)) grid_cells in
  let zone_bigs =
    List.map (fun z -> Big.nest (ion heatzone) (par_all (List.map fluxel_node (zone_cells z)))) l.zones
  in
  let disp_bigs =
    List.map
      (fun d ->
        Big.nest (ion dispenser)
          (par_all (reservoir_node d :: List.map fluxel_node d.well)))
      l.dispensers
  in
  (* Site order follows this par order: zone fluxels, dispenser fluxels, the rest *)
  let body = Big.nest (ion board) (par_all (zone_bigs @ disp_bigs @ List.map fluxel_node loose)) in
  let names =
    List.concat_map fluxel_names grid_cells @ List.map (fun (p, q) -> link_name p q) reservoirs
    |> List.sort_uniq compare
  in
  (Big.close (Face.make names) body, zoned @ welled @ loose)

(* A plain grid with heat zones and no dispensers *)
let grid ~rows ~cols ~zones = build { rows; cols; zones; dispensers = []; reservoir_droplets = 0 }

(* Plug a state into every fluxel site. [state_of] gives the state for a cell. *)
let fill (g, order) state_of = Big.comp g (ppar_all (List.map (fun p -> state_big (state_of p)) order))

(* Is a cell inside one of the layout's heat zones? *)
let in_zone l p = List.exists (fun z -> List.mem p (zone_cells z)) l.zones
