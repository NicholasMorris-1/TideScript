(* Droplet movement and dispensing rules for OpenDrop boards.

   Movement (electrowetting): a droplet on a switched-off fluxel moves to
   a linked (neighbouring) fluxel that is switched on.

   Dispensing: each dispensing unit has a fixed activation sequence
   (Board.dispenser.toggles, from OpenDropController's Dispense.java).
   Frame k of the sequence is one rule. Its left-hand side requires the
   unit's fluxels (and the landing pad) to be exactly as frame k-1 left
   them, so the frames can only fire in order. The frame that first
   switches on the landing pad takes one Droplet out of the Reservoir and
   puts it on the landing pad. An empty reservoir blocks that frame, so
   the sequence stops there.

   Plus positioned versions of activate / deactivate, so a controller
   can switch a specific fluxel. *)

open Fluxel

(* ------------------------------------------------------------------ *)
(* Building rule sides                                                *)
(* ------------------------------------------------------------------ *)

(* One site, i.e. "whatever else is in here" *)
let site = Big.id (Big.Inter (1, Face.empty))

(* A piece of a rule side: one region, and a label for each of its sites
   in order. Labels pair up the left and right sides' sites to build the
   instantiation map, so a site's contents are carried across by name. *)
type piece = Big.t * string list

(* Four open names for a fluxel's ports. In a rule they can match any
   links (including closed ones); a name shared by two pieces requires
   those two nodes to be linked. *)
let ports tag = List.init 4 (fun i -> Printf.sprintf "%s_%d" tag i)

(* A fluxel holding [marker] and the rest of its contents (a site), and
   optionally a droplet whose contents are another site. *)
let fluxel_piece ?drop ~ctrl ~names ~tag ~marker () : piece =
  let rest = tag ^ "_rest" in
  match drop with
  | None -> (Big.nest (Big.ion (Face.make names) ctrl) (Big.par (atom marker) site), [ rest ])
  | Some drop_label ->
      ( Big.nest (Big.ion (Face.make names) ctrl) (par_all [ atom marker; site; Big.nest (ion droplet) site ]),
        [ rest; drop_label ] )

(* [name] must be unique among all rules in the program: the library
   caches each rule's pattern by its name. *)
let make_rule ~name (lhs : piece list) (rhs : piece list) =
  let side ps = (ppar_all (List.map fst ps), List.concat_map snd ps) in
  let l, l_labels = side lhs and r, r_labels = side rhs in
  let index lbl =
    let rec go i = function
      | [] -> invalid_arg ("Rules: site " ^ lbl ^ " missing on the left-hand side of " ^ name)
      | x :: xs -> if x = lbl then i else go (i + 1) xs
    in
    go 0 l_labels
  in
  let eta = Fun.of_list (List.mapi (fun j lbl -> (j, index lbl)) r_labels) in
  R.parse_react_unsafe ~name ~lhs:l ~rhs:r () (Some eta)

(* ------------------------------------------------------------------ *)
(* Switching a specific fluxel                                        *)
(* ------------------------------------------------------------------ *)

let switch_at ~name ~from ~into ((r, c) as p) =
  let tag = Board.cell_id p in
  let piece marker = fluxel_piece ~ctrl:(fluxel_at r c) ~names:(ports tag) ~tag ~marker () in
  make_rule ~name:(Printf.sprintf "%s_%d_%d" name r c) [ piece from ] [ piece into ]

let activate_at   p = switch_at ~name:"activate"   ~from:inactive ~into:active p
let deactivate_at p = switch_at ~name:"deactivate" ~from:active   ~into:inactive p

(* ------------------------------------------------------------------ *)
(* Droplet movement                                                   *)
(* ------------------------------------------------------------------ *)

(* Fluxel(r, c) on the left side: any position, captured as r / c *)
let fluxel_capture r c =
  Ctrl.make "Fluxel" ~params:[ Ctrl.Cons (Some r, Expr.Any); Ctrl.Cons (Some c, Expr.Any) ] 4

(* ... and on the right side: the same position, from the captures *)
let fluxel_from r c =
  Ctrl.make "Fluxel" ~params:[ Ctrl.Expr (Expr.Var r); Ctrl.Expr (Expr.Var c) ] 4

(*   Fluxel(ra,ca)[Inactive | Droplet[d] | a]  ─link─  Fluxel(rb,cb)[Active | b]
     ->
     Fluxel(ra,ca)[Inactive | a]               ─link─  Fluxel(rb,cb)[Active | Droplet[d] | b]

   The shared name "l" is what makes the two fluxels neighbours. If the
   destination already holds a droplet, the two end up together
   (merging). *)
let move =
  let names_a = "l" :: List.tl (ports "a") and names_b = "l" :: List.tl (ports "b") in
  make_rule ~name:"move"
    [ fluxel_piece ~ctrl:(fluxel_capture "ra" "ca") ~names:names_a ~tag:"a" ~marker:inactive ~drop:"d" ();
      fluxel_piece ~ctrl:(fluxel_capture "rb" "cb") ~names:names_b ~tag:"b" ~marker:active () ]
    [ fluxel_piece ~ctrl:(fluxel_from "ra" "ca") ~names:names_a ~tag:"a" ~marker:inactive ();
      fluxel_piece ~ctrl:(fluxel_from "rb" "cb") ~names:names_b ~tag:"b" ~marker:active ~drop:"d" () ]

(*   Fluxel(r,c)[Droplet[x] | Droplet[y] | rest]
     ->
     Fluxel(r,c)[Droplet[x | y] | rest]

   Two droplets on one pad coalesce, pooling their contents. The Fluxel
   is part of the pattern so droplets waiting in a reservoir (siblings
   there too) are not merged. *)
let merge =
  let names = ports "f" in
  let lhs =
    ( Big.nest
        (Big.ion (Face.make names) (fluxel_capture "r" "c"))
        (par_all [ site; Big.nest (ion droplet) site; Big.nest (ion droplet) site ]),
      [ "rest"; "x"; "y" ] )
  and rhs =
    ( Big.nest
        (Big.ion (Face.make names) (fluxel_from "r" "c"))
        (Big.par site (Big.nest (ion droplet) (Big.par site site))),
      [ "rest"; "x"; "y" ] )
  in
  make_rule ~name:"merge" [ lhs ] [ rhs ]

(* The physics: what droplets do on their own, between controller frames *)
let physics = [ move; merge ]

(* ------------------------------------------------------------------ *)
(* Dispensing                                                         *)
(* ------------------------------------------------------------------ *)

(* Reservoir[Droplet[drop] | rest] on the left, Reservoir[rest] on the right *)
let reservoir_full ((r, c) as p) : piece =
  let tag = Board.cell_id p in
  ( Big.nest
      (Big.ion (Face.make [ tag ^ "_0" ]) (reservoir_at r c))
      (Big.par (Big.nest (ion droplet) site) site),
    [ "res_drop"; tag ^ "_rest" ] )

let reservoir_less ((r, c) as p) : piece =
  let tag = Board.cell_id p in
  (Big.nest (Big.ion (Face.make [ tag ^ "_0" ]) (reservoir_at r c)) site, [ tag ^ "_rest" ])

(* The rules for one dispensing unit, frame by frame, in order *)
let dispense (d : Board.dispenser) =
  let landing = Board.landing d in
  let cells = List.sort compare (landing :: d.well) in
  let frames = Board.frames d in
  List.mapi
    (fun k on_after ->
      let on_before = if k = 0 then [] else List.nth frames (k - 1) in
      let marker on p = if List.mem p on then active else inactive in
      (* the frame that first switches the landing pad on releases the droplet *)
      let releases = List.mem landing on_after && not (List.mem landing on_before) in
      let piece ?drop on ((r, c) as p) =
        let tag = Board.cell_id p in
        fluxel_piece ?drop ~ctrl:(fluxel_at r c) ~names:(ports tag) ~tag ~marker:(marker on p) ()
      in
      let lhs = List.map (piece on_before) cells @ (if releases then [ reservoir_full d.reservoir ] else []) in
      let rhs =
        List.map (fun p -> if releases && p = landing then piece ~drop:"res_drop" on_after p else piece on_after p) cells
        @ if releases then [ reservoir_less d.reservoir ] else []
      in
      make_rule ~name:(Printf.sprintf "dispense_%s_%d" d.name k) lhs rhs)
    frames

(* Run a whole dispense on a state: apply each frame in order. Returns the
   state after every frame, or an error naming the frame that could not
   fire. *)
let run_dispense d s =
  let rec go s acc = function
    | [] -> Ok (List.rev acc)
    | rule :: rest -> (
        match R.apply s [ rule ] with
        | Some s' -> go s' (s' :: acc) rest
        | None -> Error (Printf.sprintf "%s: frame %d did not match" d.Board.name (List.length acc)))
  in
  go s [] (dispense d)
