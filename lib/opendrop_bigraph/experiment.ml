(* OpenDrop experiments as bigraphical reactive systems.

   An experiment is a list of operations on named droplets:

     dispense ~from:Board.top_left "a"
     >> move "a" (3, 4)
     >> mix "a" "b" ~into:"ab"
     >> heat (3, 4) 95.0
     >> split "ab" ~into:("ab1", "ab2")

   Operations compose with [>>] (and [seq], [repeat]), so an experiment
   can be built from smaller ones.

   [compile] turns an experiment into one BRS, the way the OpenDrop
   controller works: each operation becomes a sequence of frames
   (electrodes and heaters to switch), and each frame becomes one
   reaction rule guarded by a program counter:

     Step(k) | <cells as frame k-1 left them>  ->  Step(k+1) | <cells after frame k>

   so frames fire in order. Droplets are not moved by the frames: the
   physics rules (Rules.move, Rules.merge) do that, in a higher priority
   class, between frames, just as real droplets respond to the
   electrodes. The two exceptions are where a frame itself creates
   droplets: dispensing (a droplet leaves the reservoir) and splitting
   (one droplet becomes two). Those frames also require the droplet to be
   where the program expects it.

   Running the BRS ([run]) builds its transition system. An experiment
   that works reaches Step(n); one that does not either gets stuck (a
   frame's precondition never holds, e.g. a droplet is not where the
   program expects it) or branches (droplets interfere, so physics can go
   more than one way). *)

open Fluxel

type pos = int * int
type axis = Horizontal | Vertical

type op =
  | Dispense of { from : Board.dispenser; name : string }
  | Move of { name : string; dest : pos }
  | Mix of { a : string; b : string; into : string; shuttles : int }
  | Split of { name : string; into : string * string; axis : axis }
  | Heat of { zone : pos; temp : float option }

type t = op list

(* ------------------------------------------------------------------ *)
(* Building experiments                                               *)
(* ------------------------------------------------------------------ *)

let empty : t = []
let ( >> ) (a : t) (b : t) : t = a @ b
let seq (es : t list) : t = List.concat es
let repeat n (e : t) : t = List.concat (List.init n (fun _ -> e))

(* Dispense a droplet from a dispensing unit's reservoir onto its landing pad *)
let dispense ~from name : t = [ Dispense { from; name } ]

(* Move a droplet to a cell, column first then row (as the OpenDrop
   backend's elec_route does) *)
let move name dest : t = [ Move { name; dest } ]

(* Bring droplet [b] onto droplet [a] (they merge), then shuttle the
   merged droplet back and forth [shuttles] times to mix it *)
let mix ?(shuttles = 2) a b ~into : t = [ Mix { a; b; into; shuttles } ]

(* Split a droplet into two, onto the cells either side of it *)
let split ?(axis = Horizontal) name ~into : t = [ Split { name; into; axis } ]

(* Set the heater of the heat zone whose top-left cell is [zone] *)
let heat zone temp : t = [ Heat { zone; temp = Some temp } ]
let heat_off zone : t = [ Heat { zone; temp = None } ]

(* ------------------------------------------------------------------ *)
(* Frames                                                             *)
(* ------------------------------------------------------------------ *)

type outcome =
  | Nothing
  | Release of { reservoir : pos; landing : pos }      (* a droplet leaves the reservoir *)
  | Divide of { centre : pos; left : pos; right : pos } (* a droplet splits in two *)

type frame = {
  label : string;
  power : (pos * bool * bool) list;                    (* cell, on before, on after *)
  heating : (pos * float option * float option) list;  (* cell, temperature before, after *)
  outcome : outcome;
}

exception Compile_error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Compile_error s)) fmt
let show (r, c) = Printf.sprintf "(%d,%d)" r c
let ( ++ ) (r, c) (dr, dc) = (r + dr, c + dc)

(* Cells from [a] to [b], column first then row; [a] itself not included *)
let route (r1, c1) (r2, c2) =
  let towards a b = if a < b then a + 1 else a - 1 in
  let rec go ((r, c) as p) acc =
    if p = (r2, c2) then List.rev acc
    else
      let next = if c <> c2 then (r, towards c c2) else (towards r r2, c) in
      go next (next :: acc)
  in
  go (r1, c1) []

(* Compile operations to frames, tracking what the controller knows:
   which electrodes are on, heater settings, and where each droplet is.
   Returns the frames and the final droplet positions. *)
let frames_of (layout : Board.layout) (ops : t) =
  let on = Hashtbl.create 64 and temp = Hashtbl.create 64 in
  let drops = ref [] and frames = ref [] in
  let is_on p = Hashtbl.mem on p in
  let in_grid (r, c) = r >= 0 && r < layout.rows && c >= 0 && c < layout.cols in
  let wells = List.concat_map (fun (d : Board.dispenser) -> d.well) layout.dispensers in
  let find name =
    match List.assoc_opt name !drops with Some p -> p | None -> fail "no droplet called %s" name
  in
  let occupant p = List.find_map (fun (n, q) -> if q = p then Some n else None) !drops in
  let fresh name = if List.mem_assoc name !drops then fail "a droplet called %s already exists" name in
  let place name p = drops := (name, p) :: List.remove_assoc name !drops in
  let remove name = drops := List.remove_assoc name !drops in
  (* switch electrodes; only cells that actually change go in the frame *)
  let emit ?(outcome = Nothing) label switches =
    let power =
      List.filter_map (fun (p, v) -> if is_on p = v then None else Some (p, is_on p, v)) switches
      |> List.sort_uniq compare
    in
    if power <> [] || outcome <> Nothing then begin
      List.iter (fun (p, _, v) -> if v then Hashtbl.replace on p () else Hashtbl.remove on p) power;
      frames := { label; power; heating = []; outcome } :: !frames
    end
  in
  let do_move ?(merge_with = None) name dest =
    let p0 = find name in
    if not (in_grid dest) then fail "move %s: %s is off the board" name (show dest);
    let cur = ref p0 in
    List.iter
      (fun q ->
        (match occupant q with
         | Some other when Some other <> merge_with ->
             fail "move %s: the route runs into droplet %s at %s" name other (show q)
         | _ -> ());
        emit (Printf.sprintf "move %s %s -> %s" name (show !cur) (show q)) [ (q, true); (!cur, false) ];
        cur := q)
      (route p0 dest);
    place name dest
  in
  let compile_op = function
    | Dispense { from = d; name } ->
        fresh name;
        if not (List.exists (fun (x : Board.dispenser) -> x.name = d.name) layout.dispensers) then
          fail "dispense %s: the board has no dispenser %s" name d.name;
        let landing = Board.landing d in
        (match occupant landing with
         | Some other -> fail "dispense %s: landing pad %s is occupied by %s" name (show landing) other
         | None -> ());
        (* as the controller does: clear the unit, then run the toggles *)
        emit (Printf.sprintf "dispense %s: clear %s" name d.name)
          (List.map (fun p -> (p, false)) (landing :: d.well));
        let released = ref false in
        List.iteri
          (fun k toggled ->
            let switches = List.map (fun p -> (p, not (is_on p))) toggled in
            let outcome =
              if (not !released) && List.mem landing toggled && not (is_on landing) then begin
                released := true;
                Release { reservoir = d.reservoir; landing }
              end
              else Nothing
            in
            emit ~outcome (Printf.sprintf "dispense %s from %s: frame %d" name d.name k) switches)
          d.toggles;
        place name landing
    | Move { name; dest } -> do_move name dest
    | Mix { a; b; into; shuttles } ->
        let m = find a in
        ignore (find b);
        if into <> a && into <> b then fresh into;
        do_move ~merge_with:(Some a) b m;
        remove a;
        remove b;
        place into m;
        let free p = in_grid p && occupant p = None && not (List.mem p wells) in
        (match List.find_opt free (List.map (( ++ ) m) [ (0, 1); (0, -1); (1, 0); (-1, 0) ]) with
         | None -> if shuttles > 0 then fail "mix %s: no free cell next to %s to shuttle into" into (show m)
         | Some n ->
             for _ = 1 to shuttles do
               do_move into n;
               do_move into m
             done)
    | Split { name; into = n1, n2; axis } ->
        let c = find name in
        fresh n1;
        fresh n2;
        let l, r = match axis with Horizontal -> (c ++ (0, -1), c ++ (0, 1)) | Vertical -> (c ++ (-1, 0), c ++ (1, 0)) in
        List.iter
          (fun p ->
            if not (in_grid p) then fail "split %s: %s is off the board" name (show p);
            match occupant p with Some o -> fail "split %s: %s is occupied by %s" name (show p) o | None -> ())
          [ l; r ];
        if not (is_on c) then fail "split %s: its electrode %s is off" name (show c);
        emit ~outcome:(Divide { centre = c; left = l; right = r })
          (Printf.sprintf "split %s at %s" name (show c))
          [ (l, true); (r, true); (c, false) ];
        remove name;
        place n1 l;
        place n2 r
    | Heat { zone; temp = t } ->
        if not (List.mem zone layout.zones) then fail "heat: no heat zone at %s" (show zone);
        let heating =
          List.filter_map
            (fun p -> let old = Hashtbl.find_opt temp p in if old = t then None else Some (p, old, t))
            (Board.zone_cells zone)
        in
        List.iter (fun (p, _, t) -> match t with Some v -> Hashtbl.replace temp p v | None -> Hashtbl.remove temp p) heating;
        if heating <> [] then
          frames :=
            { label = (match t with Some v -> Printf.sprintf "heat zone %s to %.0f °C" (show zone) v
                                    | None -> Printf.sprintf "heater off, zone %s" (show zone));
              power = []; heating; outcome = Nothing }
            :: !frames
  in
  List.iter compile_op ops;
  (List.rev !frames, List.rev !drops)

(* ------------------------------------------------------------------ *)
(* Frames to rules                                                    *)
(* ------------------------------------------------------------------ *)

let step_piece k : Rules.piece = (atom (step k), [])

let rule_of_frame ~prefix k f =
  let piece ?drop ((r, c) as p) marker =
    let tag = Board.cell_id p in
    Rules.fluxel_piece ?drop ~ctrl:(fluxel_at r c) ~names:(Rules.ports tag) ~tag ~marker ()
  in
  let power b = if b then active else inactive in
  let heater = function Some t -> heated t | None -> unheated in
  (* which cells hold a droplet in the pattern, before and after *)
  let drop_before p = match f.outcome with Divide { centre; _ } when p = centre -> Some "drop" | _ -> None in
  let drop_after p =
    match f.outcome with
    | Divide { left; right; _ } when p = left || p = right -> Some "drop"  (* both halves copy the contents *)
    | Release { landing; _ } when p = landing -> Some "res_drop"
    | _ -> None
  in
  let reservoir_l, reservoir_r =
    match f.outcome with
    | Release { reservoir; _ } -> ([ Rules.reservoir_full reservoir ], [ Rules.reservoir_less reservoir ])
    | _ -> ([], [])
  in
  let lhs =
    (step_piece k :: List.map (fun (p, b, _) -> piece ?drop:(drop_before p) p (power b)) f.power)
    @ List.map (fun (p, b, _) -> piece p (heater b)) f.heating
    @ reservoir_l
  and rhs =
    (step_piece (k + 1) :: List.map (fun (p, _, a) -> piece ?drop:(drop_after p) p (power a)) f.power)
    @ List.map (fun (p, _, a) -> piece p (heater a)) f.heating
    @ reservoir_r
  in
  Rules.make_rule ~name:(Printf.sprintf "%s_step_%d" prefix k) lhs rhs

(* ------------------------------------------------------------------ *)
(* The BRS                                                            *)
(* ------------------------------------------------------------------ *)

type brs = {
  init : Big.t;                   (* the board, all electrodes and heaters off, Step(0) *)
  physics : R.react list;         (* higher priority: droplet movement and merging *)
  steps : R.react list;           (* rule k performs frame k *)
  labels : string array;          (* what frame k does *)
  expected : (string * pos) list; (* where the program expects each droplet to end up *)
}

(* The library caches each rule's pattern by rule name, so two different
   rules must never share a name, even across experiments compiled in the
   same program. Each compiled experiment gets its own name prefix. *)
let compiled = ref 0

let compile ?(layout = Board.opendrop) ?(reagents = []) (e : t) =
  let frames, expected = frames_of layout e in
  let board = Board.fill (Board.build ~reagents layout) (fun _ -> idle) in
  incr compiled;
  let prefix = Printf.sprintf "exp%d" !compiled in
  { init = Big.ppar board (atom (step 0));
    physics = Rules.physics;
    steps = List.mapi (rule_of_frame ~prefix) frames;
    labels = Array.of_list (List.map (fun f -> f.label) frames);
    expected }

let priorities b = [ R.P_class b.physics; R.P_class b.steps ]

(* The value of the program counter in a state *)
let step_of s =
  Nodes.fold
    (fun _ c acc ->
      match (Ctrl.name c, Ctrl.params c) with
      | "Step", [ Ctrl.Val (Expr.Int k) ] -> Some k
      | _ -> acc)
    (Big.nodes s) None

(* Compare where droplets are in a state with where the program expects
   them. Returns a description of each difference (empty if none). *)
let check b s =
  let info = Render.analyse s in
  let holding =
    Hashtbl.fold
      (fun i c acc ->
        match (Ctrl.name c, Render.pos_of c) with
        | "Fluxel", Some p ->
            let n = List.length (List.filter (fun k -> Render.name info k = "Droplet") (Render.kids info i)) in
            if n > 0 then (p, n) :: acc else acc
        | _ -> acc)
      info.ctrls []
  in
  let wanted = List.map snd b.expected in
  let missing =
    List.filter_map
      (fun (n, p) -> if List.mem_assoc p holding then None else Some (Printf.sprintf "%s is not at %s" n (show p)))
      b.expected
  and extra =
    List.filter_map
      (fun (p, k) ->
        let want = List.length (List.filter (( = ) p) wanted) in
        if k > want then Some (Printf.sprintf "unexpected droplet at %s" (show p)) else None)
      holding
  in
  missing @ extra

type result = {
  graph : R.graph;
  stats : Bigraph__Rs_intf.stats;
  complete : bool;            (* false if the state limit was hit *)
  finished : int list;        (* states where every frame has run and droplets have settled *)
  stuck : int list;           (* states with nothing left to do, not finished *)
  branching : int list;       (* states with more than one successor *)
  wrong : (int * string list) list; (* finished states where droplets are not where expected *)
  trace : (int * Big.t) list; (* the run from the initial state, first successor each time *)
}

let run ?(max = 5000) b =
  let (graph, stats), complete =
    try (R.bfs ~s0:b.init ~priorities:(priorities b) ~predicates:[] ~max (fun _ _ -> ()), true)
    with R.MAX (g, s) -> ((g, s), false)
  in
  let states = R.fold_states (fun i s acc -> (i, s) :: acc) graph [] |> List.sort compare in
  let succ = Hashtbl.create 256 in
  R.iter_edges
    (fun a d _ _ -> Hashtbl.replace succ a (d :: Option.value ~default:[] (Hashtbl.find_opt succ a)))
    graph;
  let next i = List.sort_uniq compare (Option.value ~default:[] (Hashtbl.find_opt succ i)) in
  let n = Array.length b.labels in
  (* every frame has run and the droplets have settled *)
  let finished = List.filter_map (fun (i, s) -> if step_of s = Some n && next i = [] then Some i else None) states in
  let stuck = List.filter_map (fun (i, _) -> if next i = [] && not (List.mem i finished) then Some i else None) states in
  let branching = List.filter_map (fun (i, _) -> if List.length (next i) > 1 then Some i else None) states in
  let table = Hashtbl.create 256 in
  List.iter (fun (i, s) -> Hashtbl.replace table i s) states;
  let rec walk i seen acc =
    let acc = (i, Hashtbl.find table i) :: acc in
    match next i with
    | d :: _ when not (List.mem d seen) && Hashtbl.mem table d -> walk d (d :: seen) acc
    | _ -> List.rev acc
  in
  let wrong =
    List.filter_map
      (fun i -> match check b (Hashtbl.find table i) with [] -> None | ps -> Some (i, ps))
      finished
  in
  { graph; stats; complete; finished; stuck; branching; wrong; trace = walk 0 [ 0 ] [] }

(* A short description of a state in the run, for titles *)
let describe b s =
  let n = Array.length b.labels in
  match step_of s with
  | Some 0 -> "start"
  | Some k when k >= n -> Printf.sprintf "done (%d frames)" n
  | Some k -> Printf.sprintf "frame %d/%d: %s" k n b.labels.(k - 1)
  | None -> "?"
