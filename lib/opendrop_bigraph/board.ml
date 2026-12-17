(* OpenDrop boards: a grid of fluxels, 2x2 heat zones and dispensing
   units, as one bigraph.

     Board
     ├ HeatZone                      four fluxels
     │ └ Fluxel(r,c) ×4
     ├ Dispenser                     a dispensing unit
     │ ├ Reservoir(r,c)              holds n Droplets (8 by default)
     │ │ └ Droplet ×n
     │ └ Fluxel(r,c) ×4              a line of pads from the reservoir to the board edge
     └ Fluxel(r,c) ...               all other board fluxels

   Links join orthogonally neighbouring fluxels. A reservoir is linked to
   the dispenser fluxel next to it, and the dispenser fluxel nearest the
   board is linked to the board fluxel on the edge. Every Fluxel has a
   site that a state (Fluxel.state) is plugged into with [fill]. *)

open Fluxel

type side = Left | Right | Top | Bottom

(* A dispensing unit on one edge of the board. [at] is the row (Left /
   Right) or column (Top / Bottom) where it joins the board. *)
type dispenser = { side : side; at : int }

type layout = {
  rows : int;
  cols : int;
  zones : (int * int) list;          (* top-left corner of each 2x2 heat zone *)
  dispensers : dispenser list;
  reservoir_droplets : int;          (* droplets in each reservoir at the start *)
}

(* The OpenDrop example: an 8 x 16 electrode array, two heat zones and
   four dispensing units (two per side). Change positions here to match
   your cartridge. *)
let opendrop = {
  rows = 8;
  cols = 16;
  zones = [ (3, 4); (3, 10) ];
  dispensers = [ { side = Left; at = 1 }; { side = Left; at = 6 };
                 { side = Right; at = 1 }; { side = Right; at = 6 } ];
  reservoir_droplets = 8;
}

(* Port order of a Fluxel: up, right, down, left *)
let directions = [ (-1, 0); (0, 1); (1, 0); (0, -1) ]

let ( ++ ) (r, c) (dr, dc) = (r + dr, c + dc)

let zone_cells (zr, zc) = [ (zr, zc); (zr, zc + 1); (zr + 1, zc); (zr + 1, zc + 1) ]

(* The four dispenser fluxels, from the board edge outwards, and the
   reservoir beyond them. *)
let dispenser_cells ~rows ~cols { side; at } =
  let step k =
    match side with
    | Left   -> (at, -k)
    | Right  -> (at, cols - 1 + k)
    | Top    -> (-k, at)
    | Bottom -> (rows - 1 + k, at)
  in
  (List.init 4 (fun i -> step (i + 1)), step 5)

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
  if not (List.for_all in_grid zoned) then invalid_arg "Board: heat zone outside the grid";
  if List.length (List.sort_uniq compare zoned) <> List.length zoned then
    invalid_arg "Board: heat zones overlap";
  List.iter
    (fun d ->
      let limit = match d.side with Left | Right -> l.rows | Top | Bottom -> l.cols in
      if d.at < 0 || d.at >= limit then invalid_arg "Board: dispenser outside the board edge")
    l.dispensers

(* Build the board. Returns the bigraph and the cell of each site, in
   site order: site i belongs to the i-th cell of the list. All link
   names are closed. *)
let build l =
  validate l;
  let grid_cells = List.concat (List.init l.rows (fun r -> List.init l.cols (fun c -> (r, c)))) in
  let disp = List.map (dispenser_cells ~rows:l.rows ~cols:l.cols) l.dispensers in
  let fluxel_cells = grid_cells @ List.concat_map fst disp in
  let is_fluxel =
    let t = Hashtbl.create 256 in
    List.iter (fun p -> Hashtbl.replace t p ()) fluxel_cells;
    Hashtbl.mem t
  in
  (* (reservoir, the fluxel it feeds) *)
  let reservoirs = List.map (fun (fs, r) -> (r, List.nth fs 3)) disp in
  let fluxel_names p =
    List.mapi
      (fun i d ->
        let q = p ++ d in
        if is_fluxel q || List.mem (q, p) reservoirs then link_name p q else stub_name p i)
      directions
  in
  let fluxel_node ((r, c) as p) = Big.ion (Face.make (fluxel_names p)) (fluxel_at r c) in
  let reservoir_node (((r, c) as p), feeds) =
    Big.nest
      (Big.ion (Face.make [ link_name p feeds ]) (reservoir_at r c))
      (par_all (List.init l.reservoir_droplets (fun _ -> droplet_big)))
  in
  let zoned = List.concat_map zone_cells l.zones in
  let loose = List.filter (fun p -> not (List.mem p zoned)) grid_cells in
  let zone_bigs =
    List.map (fun z -> Big.nest (ion heatzone) (par_all (List.map fluxel_node (zone_cells z)))) l.zones
  in
  let disp_bigs =
    List.map2
      (fun (fs, _) res -> Big.nest (ion dispenser) (par_all (reservoir_node res :: List.map fluxel_node fs)))
      disp reservoirs
  in
  (* Site order follows this par order: zone fluxels, dispenser fluxels, the rest *)
  let body = Big.nest (ion board) (par_all (zone_bigs @ disp_bigs @ List.map fluxel_node loose)) in
  let names =
    List.concat_map fluxel_names fluxel_cells @ List.map (fun (p, q) -> link_name p q) reservoirs
    |> List.sort_uniq compare
  in
  (Big.close (Face.make names) body, zoned @ List.concat_map fst disp @ loose)

(* A plain grid with heat zones and no dispensers *)
let grid ~rows ~cols ~zones = build { rows; cols; zones; dispensers = []; reservoir_droplets = 0 }

(* Plug a state into every fluxel site. [state_of] gives the state for a cell. *)
let fill (g, order) state_of = Big.comp g (ppar_all (List.map (fun p -> state_big (state_of p)) order))

(* Is a cell inside one of the layout's heat zones? *)
let in_zone l p = List.exists (fun z -> List.mem p (zone_cells z)) l.zones
