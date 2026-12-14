(* The OpenDrop electrode array: a rows x cols grid of fluxels (8 x 14 by
   default).

   Place graph:  Grid.(Fluxel | Fluxel | ...)    all cells are siblings
   Link graph:   neighbouring cells share one link, between the East port
                 of the left cell and the West port of the right one (and
                 South/North for the cell below)

   Link names (r = row, c = column, both from 0):

     h<r>_<k>  vertical boundary k in row r, k = 0..cols.
               Cell (r,c) has West = h<r>_<c>, East = h<r>_<c+1>.
     v<k>_<c>  horizontal boundary k in column c, k = 0..rows.
               Cell (r,c) has North = v<r>_<c>, South = v<r+1>_<c>.

   Neighbours therefore use the same name, and Big.par joins them into one
   link. A boundary on the edge of the board (k = 0, or k = cols / rows) has
   a single port on it: that is how a border cell looks. *)

module Big = Bigraph__Big
module Ctrl = Bigraph__Ctrl
module Face = Bigraph__Face

let rows = 8
let cols = 14
let c_grid = Ctrl.make "Grid" 0

let h r k = Printf.sprintf "h%d_%d" r k
let v k c = Printf.sprintf "v%d_%d" k c

(* [grid ?rows ?cols init] builds the board. [init r c] gives the starting
   contents of cell (r,c) as [(active, droplet)], with [droplet] as in
   [Fluxel.fluxel]. *)
let grid ?(rows = rows) ?(cols = cols) init =
  let cell r c =
    let active, droplet = init r c in
    Fluxel.fluxel
      ~w:(h r c) ~e:(h r (c + 1))
      ~n:(v r c) ~s:(v (r + 1) c)
      ~active ?droplet ()
  in
  let cells = List.concat (List.init rows (fun r -> List.init cols (cell r))) in
  Big.nest (Big.ion Face.empty c_grid) (Fluxel.par_all cells)

(* Every electrode off, no droplets. *)
let empty_board () = grid (fun _ _ -> (false, None))

(* An example start state: a NaCl droplet at (3,2) with the electrode to its
   right switched on, and a dye droplet at (3,10). *)
let example_board () =
  grid (fun r c ->
      match (r, c) with
      | 3, 2 -> (false, Some [ "nacl" ])
      | 3, 3 -> (true, None)
      | 3, 10 -> (false, Some [ "dye" ])
      | _ -> (false, None))
