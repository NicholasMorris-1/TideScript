(* Presentable Graphviz output for OpenDrop bigraphs.

   Big.to_dot draws the place graph as a tree of arrows, which is
   unreadable for a whole board. This renderer reads the same bigraph
   (nodes, place graph, link graph) and draws it the way bigraphs are
   usually drawn, laid out like the physical board:

   - nodes with (row, col) parameters (Fluxel, Reservoir) are boxes
     pinned at their grid position;
   - their children (Active, Heated(t), Droplet, ...) are shown inside
     the box rather than as separate nodes;
   - nodes that contain positioned nodes (Board, HeatZone, Dispenser)
     are drawn as rounded regions behind what they contain;
   - links are lines between the nodes they connect (one-port stubs are
     not drawn);
   - an empty site is a dashed "site i" box inside its node.

   Positions are pinned, so the output uses the neato engine (set in the
   file); `dot -Tsvg file.dot` honours that. *)

open Fluxel

let spacing = 1.35   (* inches between fluxel centres *)
let size    = 0.95   (* fluxel box width and height, inches *)

let pos_of ctrl =
  match Ctrl.params ctrl with
  | [ Ctrl.Val (Expr.Int r); Ctrl.Val (Expr.Int c) ] -> Some (r, c)
  | _ -> None

let heat_of ctrl =
  match Ctrl.params ctrl with
  | [ Ctrl.Val (Expr.Float t) ] -> Some t
  | [ Ctrl.Val (Expr.Int t) ] -> Some (float_of_int t)
  | _ -> None

let centre (r, c) = (float_of_int c *. spacing, -.float_of_int r *. spacing)

(* ------------------------------------------------------------------ *)
(* HTML-label helpers                                                 *)
(* ------------------------------------------------------------------ *)

let esc s =
  String.to_seq s
  |> Seq.map (function '&' -> "&amp;" | '<' -> "&lt;" | '>' -> "&gt;" | ch -> String.make 1 ch)
  |> List.of_seq |> String.concat ""

let font ?(size = 8) ?(color = "#333333") s =
  Printf.sprintf "<FONT POINT-SIZE=\"%d\" COLOR=\"%s\">%s</FONT>" size color s

let td ?(attrs = "") s = Printf.sprintf "<TD%s>%s</TD>" attrs s

let column rows =
  "<<TABLE BORDER=\"0\" CELLBORDER=\"0\" CELLSPACING=\"0\" CELLPADDING=\"1\">"
  ^ String.concat "" (List.map (fun r -> "<TR>" ^ r ^ "</TR>") rows)
  ^ "</TABLE>>"

(* ------------------------------------------------------------------ *)
(* Reading the bigraph                                                *)
(* ------------------------------------------------------------------ *)

type info = {
  ctrls : (int, Ctrl.t) Hashtbl.t;
  children : (int, int list) Hashtbl.t;   (* node -> child nodes, sorted *)
  parent : (int, int) Hashtbl.t;          (* node -> parent node *)
  sites : (int, int list) Hashtbl.t;      (* node -> sites directly inside it *)
}

let push t k v = Hashtbl.replace t k (v :: Option.value ~default:[] (Hashtbl.find_opt t k))

let analyse b =
  let ctrls = Hashtbl.create 256 in
  Nodes.iter (fun i c -> Hashtbl.replace ctrls i c) (Big.nodes b);
  let p = Big.place b in
  let children = Hashtbl.create 256 and parent = Hashtbl.create 256 and sites = Hashtbl.create 256 in
  List.iter (fun (a, ch) -> Hashtbl.replace parent ch a; push children a ch) (Place.edges (Place.nn p));
  Hashtbl.filter_map_inplace (fun _ l -> Some (List.sort compare l)) children;
  List.iter (fun (n, s) -> push sites n s) (Place.edges (Place.ns p));
  { ctrls; children; parent; sites }

let kids info i = Option.value ~default:[] (Hashtbl.find_opt info.children i)
let ctrl info i = Hashtbl.find info.ctrls i
let name info i = Ctrl.name (ctrl info i)
let position info i = pos_of (ctrl info i)

(* ------------------------------------------------------------------ *)
(* Styles                                                             *)
(* ------------------------------------------------------------------ *)

let blue      = "#1f6fb2"
let orange    = "#d35400"
let green_bg  = "#c9efc9"
let green     = "#2e8b57"

(* fill, border, style, label shown on the region *)
let container_style = function
  | "Board"     -> ("#f4f4f4", "#9a9a9a", "rounded,filled", "")
  | "HeatZone"  -> ("#fde0c5", "#e67e22", "rounded,filled,dashed", "")
  | "Dispenser" -> ("#dbe8f6", "#3d7ebf", "rounded,filled,dashed", "")
  | n           -> ("#eeeeee", "#999999", "rounded,filled", n)

(* Markers that are shown another way (or are the default and not shown) *)
let shown_specially = [ "Droplet"; "Heated"; "Active"; "Inactive"; "Unheated" ]

let site_cell ss =
  td ~attrs:" BORDER=\"1\" STYLE=\"dashed\" COLOR=\"#aaaaaa\""
    (font ~size:7 ~color:"#888888" ("site " ^ String.concat "," (List.map string_of_int (List.sort compare ss))))

(* Reagents carried by a droplet node, e.g. "A+B" *)
let reagents_of info d =
  List.filter_map
    (fun k ->
      match (name info k, Ctrl.params (ctrl info k)) with
      | "Reagent", [ Ctrl.Val (Expr.Str s) ] -> Some s
      | _ -> None)
    (kids info d)
  |> String.concat "+"

let fluxel_node info i (r, c) =
  let ks = kids info i in
  let has n = List.exists (fun k -> name info k = n) ks in
  let drop_nodes = List.filter (fun k -> name info k = "Droplet") ks in
  let droplets = List.length drop_nodes in
  let contents =
    List.map (reagents_of info) drop_nodes |> List.filter (( <> ) "") |> String.concat " / "
  in
  let heat = List.find_map (fun k -> if name info k = "Heated" then heat_of (ctrl info k) else None) ks in
  let others = List.filter (fun k -> not (List.mem (name info k) shown_specially)) ks in
  let coord = td (font ~size:7 ~color:"#999999" (Printf.sprintf "%d,%d" r c)) in
  let middle =
    if droplets > 0 then td (font ~size:22 ~color:blue (String.concat "" (List.init droplets (fun _ -> "●"))))
    else
      match Hashtbl.find_opt info.sites i with
      | Some ss -> site_cell ss
      | None -> td (font ~size:22 " ")
  in
  let bottom =
    match heat with
    | Some t -> td (font ~size:9 ~color:orange (Printf.sprintf "<B>%.0f °C</B>" t))
    | None -> td (font ~size:9 " ")
  in
  let carried = if contents = "" then [] else [ td (font ~size:8 ~color:blue (esc contents)) ] in
  let extra = carried @ List.map (fun k -> td (font ~size:7 (esc (name info k)))) others in
  let fill, border, pen = if has "Active" then (green_bg, green, 2.5) else ("#ffffff", "#666666", 1.2) in
  Printf.sprintf
    "style=\"rounded,filled\", fillcolor=\"%s\", color=\"%s\", penwidth=%.1f, tooltip=\"Fluxel(%d,%d)\", label=%s"
    fill border pen r c (column ([ coord; middle; bottom ] @ extra))

let reservoir_node info i (r, c) =
  let drops = List.filter (fun k -> name info k = "Droplet") (kids info i) in
  let n = List.length drops in
  let reagent = match drops with d :: _ -> reagents_of info d | [] -> "" in
  Printf.sprintf
    "style=\"rounded,filled\", fillcolor=\"#2f6fa7\", color=\"#1d4f7c\", penwidth=1.5, tooltip=\"Reservoir(%d,%d)\", label=%s"
    r c
    (column ([ td (font ~size:9 ~color:"#ffffff" "<B>Reservoir</B>");
               td (font ~size:12 ~color:"#ffffff" (Printf.sprintf "● × %d" n)) ]
             @ if reagent = "" then [] else [ td (font ~size:9 ~color:"#ffffff" (esc reagent)) ]))

let other_node info i =
  Printf.sprintf "style=\"rounded,filled\", fillcolor=\"#ffffff\", color=\"#666666\", label=\"%s\"" (name info i)

let legend ~with_sites =
  let swatch ?(style = "") fill border =
    td ~attrs:(Printf.sprintf " WIDTH=\"22\" HEIGHT=\"16\" BGCOLOR=\"%s\" COLOR=\"%s\" BORDER=\"1\"%s" fill border style)
      ""
  in
  let text s = td ~attrs:" ALIGN=\"LEFT\"" (font ~size:11 s) in
  let entries =
    [ (swatch "#ffffff" "#666666", "Fluxel (off)");
      (swatch green_bg green, "Fluxel (active)");
      (td (font ~size:16 ~color:blue "●"), "Droplet");
      (td (font ~size:10 ~color:orange "<B>°C</B>"), "Heated fluxel");
      (swatch "#fde0c5" "#e67e22" ~style:" STYLE=\"dashed\"", "Heat zone");
      (swatch "#dbe8f6" "#3d7ebf" ~style:" STYLE=\"dashed\"", "Dispensing unit");
      (swatch "#2f6fa7" "#1d4f7c", "Reservoir");
      (td (font ~size:14 ~color:"#606060" "<B>—</B>"), "Link (neighbours)") ]
    @ if with_sites then [ (swatch "#ffffff" "#aaaaaa" ~style:" STYLE=\"dashed\"", "Site (state goes here)") ] else []
  in
  "<<TABLE BORDER=\"1\" COLOR=\"#cccccc\" CELLBORDER=\"0\" CELLSPACING=\"6\" CELLPADDING=\"2\" BGCOLOR=\"#ffffff\"><TR>"
  ^ String.concat "" (List.map (fun (s, t) -> s ^ text t) entries)
  ^ "</TR></TABLE>>"

(* ------------------------------------------------------------------ *)
(* DOT output                                                         *)
(* ------------------------------------------------------------------ *)

let to_dot ?(title = "") ?(show_legend = true) b =
  let info = analyse b in
  let buf = Buffer.create 65536 in
  let pr fmt = Printf.bprintf buf fmt in
  let all = Hashtbl.fold (fun i _ acc -> i :: acc) info.ctrls [] |> List.sort compare in
  let positioned = List.filter_map (fun i -> Option.map (fun p -> (i, p)) (position info i)) all in
  (* positioned nodes below i, not looking inside positioned nodes *)
  let rec pdesc i =
    List.concat_map (fun k -> if position info k <> None then [ k ] else pdesc k) (kids info i)
  in
  let is_container i = position info i = None && pdesc i <> [] in
  let rec height i =
    List.fold_left (fun m k -> if is_container k then max m (1 + height k) else m) 0 (kids info i)
  in
  let rec depth i = match Hashtbl.find_opt info.parent i with Some p -> 1 + depth p | None -> 0 in
  let half = size /. 2. in
  let box_of k =
    let x, y = centre (Option.get (position info k)) in
    (x -. half, y -. half, x +. half, y +. half)
  in
  let union (a0, b0, a1, b1) (c0, d0, c1, d1) = (min a0 c0, min b0 d0, max a1 c1, max b1 d1) in
  let empty = (infinity, infinity, neg_infinity, neg_infinity) in
  let containers =
    List.filter is_container all
    |> List.map (fun i ->
           let x0, y0, x1, y1 = List.fold_left (fun bb k -> union bb (box_of k)) empty (pdesc i) in
           let h = height i in
           let pad = 0.1 +. (0.25 *. float_of_int h) in
           let _, _, _, label = container_style (name info i) in
           let top = if label <> "" then 0.4 else 0. in
           (i, (x0 -. pad, y0 -. pad, x1 +. pad, y1 +. pad +. top)))
    |> List.stable_sort (fun (a, _) (b, _) -> compare (depth a) (depth b))
  in
  let bbox =
    List.fold_left (fun bb (_, r) -> union bb r) empty containers
    |> fun bb -> List.fold_left (fun bb (k, _) -> union bb (box_of k)) bb positioned
  in
  pr "graph \"opendrop\" {\n";
  pr "  layout=neato; outputorder=nodesfirst; splines=line; overlap=true; pad=0.4; bgcolor=\"white\";\n";
  if title <> "" then
    pr "  label=\"%s\"; labelloc=t; fontsize=24; fontname=\"Helvetica-Bold\"; fontcolor=\"#333333\";\n" (esc title);
  pr "  node [shape=box, fixedsize=true, fontname=\"Helvetica\"];\n";
  pr "  edge [color=\"#606060\", penwidth=2];\n\n";
  pr "  // regions (drawn first, so they sit behind what they contain)\n";
  List.iter
    (fun (i, (x0, y0, x1, y1)) ->
      let fill, border, style, label = container_style (name info i) in
      pr "  c%d [style=\"%s\", fillcolor=\"%s\", color=\"%s\", penwidth=1.5, width=%.3f, height=%.3f, pos=\"%.3f,%.3f!\", label=\"%s\", labelloc=t, fontsize=16, fontcolor=\"#555555\", tooltip=\"%s\"];\n"
        i style fill border (x1 -. x0) (y1 -. y0) ((x0 +. x1) /. 2.) ((y0 +. y1) /. 2.) (esc label) (name info i))
    containers;
  pr "\n  // fluxels, reservoirs and other positioned nodes\n";
  List.iter
    (fun (i, ((r, c) as p)) ->
      let x, y = centre p in
      let attrs =
        match name info i with
        | "Fluxel" -> fluxel_node info i (r, c)
        | "Reservoir" -> reservoir_node info i (r, c)
        | _ -> other_node info i
      in
      pr "  n%d [width=%.3f, height=%.3f, pos=\"%.3f,%.3f!\", %s];\n" i size size x y attrs)
    positioned;
  pr "\n  // links\n";
  let hubs = ref 0 in
  Link.iter
    (fun e ->
      let ends =
        Ports.fold (fun n _ acc -> n :: acc) (Link.edge_ports e) []
        |> List.sort_uniq compare
        |> List.filter (fun n -> position info n <> None)
      in
      match ends with
      | [ a; b ] -> pr "  n%d -- n%d;\n" a b
      | _ :: _ :: _ ->
          (* a link joining three or more nodes: a small hub at their centre *)
          let pts = List.map (fun n -> centre (Option.get (position info n))) ends in
          let k = float_of_int (List.length pts) in
          let cx = List.fold_left (fun s (x, _) -> s +. x) 0. pts /. k
          and cy = List.fold_left (fun s (_, y) -> s +. y) 0. pts /. k in
          incr hubs;
          pr "  h%d [shape=point, width=0.08, pos=\"%.3f,%.3f!\"];\n" !hubs cx cy;
          List.iter (fun n -> pr "  h%d -- n%d;\n" !hubs n) ends
      | _ -> ())
    (Big.link b);
  if show_legend && positioned <> [] then begin
    let x0, y0, x1, _ = bbox in
    let with_sites = Hashtbl.length info.sites > 0 in
    pr "\n  legend [shape=plaintext, fixedsize=false, pos=\"%.3f,%.3f!\", label=%s];\n"
      ((x0 +. x1) /. 2.) (y0 -. 0.6) (legend ~with_sites)
  end;
  pr "}\n";
  Buffer.contents buf

let write ?title ?show_legend file b =
  let oc = open_out file in
  output_string oc (to_dot ?title ?show_legend b);
  close_out oc;
  Printf.printf "wrote %s\n" file

(* The library's own DOT output, for comparison / debugging *)
let write_raw file b =
  let oc = open_out file in
  output_string oc (Big.to_dot b "bigraph");
  close_out oc;
  Printf.printf "wrote %s\n" file
