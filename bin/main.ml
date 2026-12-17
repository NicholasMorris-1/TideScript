(* The TideScript compiler.

   Reads a .tide program (from a file, or stdin if none is given) and
   either interprets it, as it always has, or compiles it for a hardware
   backend:

     tidescript program.tide                      interpret, print the state
     tidescript --target opendrop program.tide    compile, print the IR
     tidescript --target opendrop --emit brs ...  build and run the BRS
     tidescript --target opendrop --emit dot ...  and write it as diagrams

   Compiling goes through the IR: a flat list of atomic steps over named
   samples, written as JSON. A backend reads that JSON and builds its own
   representation -- for OpenDrop, a bigraphical reactive system. *)

open Tidescript
module From_ir = Opendrop_bigraph.From_ir
module Experiment = Opendrop_bigraph.Experiment
module Render = Opendrop_bigraph.Render

let usage =
  "tidescript [options] [file.tide]\n\n\
   Reads a TideScript program from <file.tide>, or from stdin if no file is\n\
   given. With no --target the program is interpreted and the resulting state\n\
   printed; with one it is compiled for that backend.\n\n\
   Options:"

type emit = State | Ir | Brs | Dot

let emit_of_string = function
  | "state" -> Some State
  | "ir" | "json" -> Some Ir
  | "brs" | "bigraph" -> Some Brs
  | "dot" | "diagrams" -> Some Dot
  | _ -> None

(* ------------------------------------------------------------------ *)
(* Writing diagrams                                                   *)
(* ------------------------------------------------------------------ *)

let rec mkdir_p dir =
  if dir <> "" && dir <> "." && dir <> "/" && not (Sys.file_exists dir) then (
    mkdir_p (Filename.dirname dir);
    try Sys.mkdir dir 0o755 with Sys_error _ -> ())

let write_file file text =
  let oc = open_out file in
  output_string oc text;
  close_out oc

(* Graphviz renders the .dot files; it may not be installed, so a failure
   is reported once rather than per file. *)
let to_svg file =
  let svg = Filename.remove_extension file ^ ".svg" in
  Sys.command (Printf.sprintf "dot -Tsvg %s -o %s" (Filename.quote file) (Filename.quote svg)) = 0

let () =
  let target = ref None in
  let emit = ref None in
  let output = ref None in
  let input = ref None in
  let svg = ref false in
  let cycles = ref 2 in
  let bad fmt = Printf.ksprintf (fun s -> raise (Arg.Bad s)) fmt in
  let specs =
    [
      ( "--target",
        Arg.String
          (fun s ->
            match Target.of_string s with
            | Some t -> target := Some t
            | None ->
                bad "unknown target %s (known targets: %s)" s
                  (String.concat ", " Target.names)),
        Printf.sprintf "<name> compile for this backend (%s)"
          (String.concat ", " Target.names) );
      ( "--emit",
        Arg.String
          (fun s ->
            match emit_of_string s with
            | Some e -> emit := Some e
            | None -> bad "unknown output %s (expected: state, ir or brs)" s),
        "<state|ir|brs|dot> what to produce (default: ir with --target, state without)" );
      ( "-o",
        Arg.String (fun s -> output := Some s),
        "<file> write to this file instead of stdout (--emit dot: a directory)" );
      ("--svg", Arg.Set svg, " with --emit dot, also render each diagram with Graphviz");
      ( "--cycles",
        Arg.Set_int cycles,
        "<n> shuttle cycles a wait is modelled by (default 2; see From_ir.timing)" );
      ( "--list-targets",
        Arg.Unit
          (fun () ->
            List.iter print_endline Target.names;
            exit 0),
        " list the backends this compiler knows about" );
    ]
  in
  let anon s =
    match !input with
    | None -> input := Some s
    | Some _ -> bad "only one input file can be given (got %s as well)" s
  in
  (try Arg.parse (Arg.align specs) anon usage
   with Arg.Bad msg ->
     prerr_endline (String.trim msg);
     exit 2);

  let emit = match (!emit, !target) with
    | Some e, _ -> e
    | None, Some _ -> Ir
    | None, None -> State
  in

  let die fmt = Printf.ksprintf (fun s -> prerr_endline ("tidescript: " ^ s); exit 1) fmt in

  let channel, close =
    match !input with
    | None -> (stdin, fun () -> ())
    | Some f -> (
        match open_in f with
        | ic -> (ic, fun () -> close_in ic)
        | exception Sys_error msg -> die "%s" msg)
  in
  let program =
    let lexbuf = Lexing.from_channel channel in
    match Parser.toplevel Lexer.token lexbuf with
    | e ->
        close ();
        e
    | exception e ->
        close ();
        let where =
          let p = Lexing.lexeme_start_p lexbuf in
          Printf.sprintf "%s:%d:%d"
            (Option.value !input ~default:"<stdin>")
            p.pos_lnum
            (p.pos_cnum - p.pos_bol)
        in
        die "%s: parse error (%s)" where (Printexc.to_string e)
  in

  let write s =
    match !output with
    | None -> print_string s
    | Some f ->
        let oc = open_out f in
        output_string oc s;
        close_out oc
  in

  match emit with
  | State ->
      let env, _ = Syntax.eval_expr program Syntax.init_env in
      Functions.print_env env None
  | Ir -> (
      let target =
        match !target with
        | Some t -> t
        | None -> die "--emit ir needs a --target (known targets: %s)" (String.concat ", " Target.names)
      in
      match Ir.of_expression ?source:!input ~target:(Target.to_string target) program with
      | ir -> write (Ir.to_string ir ^ "\n")
      | exception Ir.Lower_error msg -> die "%s" msg)
  | Brs | Dot -> (
      let target =
        match !target with
        | Some t -> t
        | None ->
            die "this needs a --target (known targets: %s)" (String.concat ", " Target.names)
      in
      (match target with
      | Target.Opendrop -> ());
      (* .tide -> IR -> JSON -> IR -> BRS. The IR goes out and comes back
         through JSON even here, so the compiler exercises the same path a
         backend reading a file would take. *)
      let ir =
        try Ir.of_string (Ir.to_string (Ir.of_expression ?source:!input ~target:(Target.to_string target) program))
        with
        | Ir.Lower_error msg -> die "%s" msg
        | Ir.Read_error msg -> die "the IR did not read back: %s" msg
      in
      let b =
        try From_ir.brs ~cycles:!cycles ir with
        | From_ir.Read_error msg -> die "%s" msg
        | Experiment.Compile_error msg -> die "%s" msg
      in
      let name = Filename.remove_extension (Filename.basename (Option.value !input ~default:"program")) in
      Printf.printf "%s -> %s\n" (Option.value !input ~default:"<stdin>") (Target.to_string target);
      Printf.printf "reservoirs: %s\n" (From_ir.describe ir);
      Printf.printf "frames: %d\n" (Array.length b.Experiment.labels);
      List.iter (fun l -> Printf.printf "%s\n" l) (From_ir.timing ~cycles:!cycles ir);

      let r = Experiment.run b in
      Printf.printf "states: %d, transitions: %d, explored in %.1fs%s\n" r.Experiment.stats.states
        r.Experiment.stats.trans r.Experiment.stats.time
        (if r.Experiment.complete then "" else " (state limit hit)");
      Printf.printf "finished: %d, stuck: %d, branching: %d, wrong: %d\n"
        (List.length r.Experiment.finished)
        (List.length r.Experiment.stuck)
        (List.length r.Experiment.branching)
        (List.length r.Experiment.wrong);
      List.iter
        (fun (d, (row, col)) -> Printf.printf "  %s at (%d,%d)\n" d row col)
        b.Experiment.expected;
      List.iter
        (fun (i, ds) -> Printf.printf "  state %d: %s not where expected\n" i (String.concat ", " ds))
        r.Experiment.wrong;

      match emit with
      | Dot ->
          let dir = Option.value !output ~default:(Filename.concat "dot_output" name) in
          mkdir_p dir;
          (* A board diagram per state, plus the transition system. The
             library's transition dot links each node to "<i>.svg" in the
             same directory, so the states are named to match and the
             graph is clickable once rendered. *)
          let files =
            Opendrop_bigraph.Fluxel.R.fold_states
              (fun i s acc ->
                let file = Filename.concat dir (Printf.sprintf "%d.dot" i) in
                write_file file (Render.to_dot ~title:(Experiment.describe b s) s);
                file :: acc)
              r.Experiment.graph []
            |> List.rev
          in
          let ts = Filename.concat dir "transitions.dot" in
          write_file ts (Opendrop_bigraph.Fluxel.R.to_dot r.Experiment.graph ~path:dir ~name);
          let files = files @ [ ts ] in
          Printf.printf "wrote %d diagrams to %s/\n" (List.length files) dir;
          if !svg then
            let ok = List.filter to_svg files in
            if ok = [] then
              prerr_endline
                "tidescript: no diagram could be rendered; is Graphviz (dot) installed?"
            else Printf.printf "rendered %d of them as svg\n" (List.length ok)
      | _ -> ())
