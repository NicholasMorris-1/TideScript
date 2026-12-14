(*Initalise bytestring for opendrop fluxels*)
let opendrop_bs = Bytes.make 16 (Char.chr 0)


(* Function to toggle bit values in bytearray, used mainly for electrode activation *)
let togglebit bs byten bitn =
  let byte = Bytes.get bs byten in
  let mask = Int.shift_left 1 bitn in
  let b = Char.chr @@ Int.logxor (Char.code byte) mask in
  Bytes.set bs byten b


(*Function to toggle whole bytes in bytearray, used mainly for temp setting *)
let togglebyte bs byten t =
  let bs2 = Bytes.copy bs in
  Bytes.set bs2 byten (Char.chr t);
  bs2
(*function to dispense a droplet*)


(*Function that routes a droplet, via a series of electrode activations (using togglebit)*)
let rec elec_route bs x1 y1 x2 y2 =
  match (x1, y1, x2, y2) with
  | (x1, y1, x2, y2) when x1 = x2 && y1 = y2 ->   []

  | (x1, y1, x2, y2) when x1 < x2 ->
      List.cons (togglebit bs (x1 + 1) y1) (elec_route bs (x1 + 1) y1 x2 y2)

  | (x1, y1, x2, y2) when x1 > x2 ->
      List.cons (togglebit bs (x1 - 1) y1) (elec_route bs (x1 - 1) y1 x2 y2)

  | (x1, y1, x2, y2) when y1 < y2 ->
      List.cons (togglebit bs x1 (y1 + 1)) (elec_route bs x1 (y1 + 1) x2 y2)

  | (x1, y1, x2, y2) when y1 > y2 ->
      List.cons (togglebit bs x1 (y1 - 1)) (elec_route bs x1 (y1 - 1) x2 y2)

  | _ ->

      failwith "Invalid move"

let elec_dispense locs bs var id =
  match id with
    | 0  -> Hashtbl.add locs var (1,1); elec_route bs 0 0 1 1
    | 1  -> Hashtbl.add locs var (1,6); elec_route bs 0 4 1 6
    | 2  -> Hashtbl.add locs var (0,0); elec_route bs 15 0 14 1
    | 3  -> Hashtbl.add locs var (15, 6); elec_route bs 15 4 15 6
    | _  -> failwith "Invalid Well"


(*Function that moves a droplet using the lower level route abstraction, also looks up and updates hash table*)
let elec_move locs bs var x y =
  match Hashtbl.find_opt locs var with
  | Some (currentX, currentY) ->
    let fluxel_route = elec_route bs currentX currentY x y in
    Hashtbl.replace locs var (x, y);
    fluxel_route
  | None ->
    failwith "Droplet not found in location hash table"

(*Function that finds a suitable fluxel location to move two droplets onto*)
let find_destination (x1, y1) (x2, y2) =
  match (x1 > x2, y1 > y2) with
  | (true, true) -> x1 - x2, y1 - y2
  | (true, false) -> x1 - x2, y2 - y1
  | (false, true) -> x2 - x1, y1 - y2
  | (false, false) -> x2 - x1, y2 - y1

(*Function that uses the route and find destination abstractions to mix two droplets*)
let elec_mix locs bs v1 v2 =
  let (x, y) = find_destination (Hashtbl.find locs v1) (Hashtbl.find locs v2) in
  let b1 = elec_move locs v1 bs x y in
  let b2 = elec_move locs v2 bs x y in
  b1 @ b2
