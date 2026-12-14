(* A single OpenDrop fluxel (electrode cell) as a bigraph.

   Place graph of one cell:

     Fluxel
     ├── West{w}  East{e}  North{n}  South{s}    neighbour ports (atomic)
     ├── Active | Inactive                       electrode state (atomic)
     └── Droplet                                 optional
         ├── Chem{nacl}                          zero or more chemicals; the
         └── Chem{dye}                           link names the species

   Directions. In this version of the bigraph library a node's ports are an
   unordered multiset: [Big.ion] attaches every name to the node, with no
   position. A Fluxel with four links could not tell its East link from its
   West one. So each direction is its own small child node with one port.
   The East node of a cell and the West node of the cell to its right share
   a link (and likewise South/North). A rule such as "move east" then
   matches  Fluxel.(East{x} | Droplet | id) || Fluxel.(West{x} | Active | id).

   Electrode state. On/off is a nested node, not two different Fluxel
   controls, so a rule that switches an electrode rewrites only that node
   and leaves the rest of the cell in a site. *)

module Big = Bigraph__Big
module Ctrl = Bigraph__Ctrl
module Face = Bigraph__Face

(* ---------- Controls ---------- *)

let c_fluxel = Ctrl.make "Fluxel" 0
let c_west = Ctrl.make "West" 1
let c_east = Ctrl.make "East" 1
let c_north = Ctrl.make "North" 1
let c_south = Ctrl.make "South" 1
let c_active = Ctrl.make "Active" 0 (* electrode energised *)
let c_inactive = Ctrl.make "Inactive" 0 (* electrode off *)
let c_droplet = Ctrl.make "Droplet" 0

(* A chemical species inside a droplet. Its port links to an outer name that
   identifies the species ("nacl", "dye", ...). Chem nodes on the same link
   are the same species, even in different droplets or cells. *)
let c_chem = Ctrl.make "Chem" 1

(* ---------- Building blocks ---------- *)

(* Parallel composition of a list of bigraphs (one root, shared names). *)
let par_all = List.fold_left Big.par Big.one

let port ctrl name = Big.atom (Face.make [ name ]) ctrl

let ports ~w ~e ~n ~s =
  par_all
    [ port c_west w; port c_east e; port c_north n; port c_south s ]

let state ~active = Big.atom Face.empty (if active then c_active else c_inactive)

let chem species = Big.atom (Face.make [ species ]) c_chem

(* [droplet ["nacl"; "dye"]] = Droplet.(Chem{nacl} | Chem{dye}).
   A species listed twice gives two Chem nodes on one link, so the count
   can stand for a rough amount. *)
let droplet species =
  Big.nest (Big.ion Face.empty c_droplet) (par_all (List.map chem species))

(* [fluxel ~w ~e ~n ~s ~active ?droplet ()]
   [w e n s] are the link names of the four neighbour ports.
   - [droplet = None]           empty cell
   - [droplet = Some []]        a droplet with no chemical information
   - [droplet = Some ["nacl"]]  a droplet holding NaCl *)
let fluxel ~w ~e ~n ~s ~active ?droplet:contents () =
  let contents =
    match contents with None -> [] | Some species -> [ droplet species ]
  in
  Big.nest
    (Big.ion Face.empty c_fluxel)
    (par_all ((ports ~w ~e ~n ~s :: state ~active :: contents)))
