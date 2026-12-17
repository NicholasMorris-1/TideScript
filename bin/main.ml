(* The TideScript compiler.

   Reads a .tide program (from a file, or stdin if none is given) and
   either interprets it, as it always has, or compiles it for a hardware
   backend:

     tidescript program.tide                      interpret, print the state
     tidescript --target opendrop program.tide    compile, print the IR
     tidescript --target opendrop --emit brs ...  (not implemented yet)

   Compiling goes through the IR: a flat list of atomic steps over named
   samples, written as JSON. A backend reads that JSON and builds its own
   representation -- for OpenDrop, a bigraphical reactive system. *)

open Tidescript

let usage =
  "tidescript [options] [file.tide]\n\n\
   Reads a TideScript program from <file.tide>, or from stdin if no file is\n\
   given. With no --target the program is interpreted and the resulting state\n\
   printed; with one it is compiled for that backend.\n\n\
   Options:"

type emit = State | Ir | Brs

let emit_of_string = function
  | "state" -> Some State
  | "ir" | "json" -> Some Ir
  | "brs" | "bigraph" -> Some Brs
  | _ -> None

let () =
  let target = ref None in
  let emit = ref None in
  let output = ref None in
  let input = ref None in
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
        "<state|ir|brs> what to produce (default: ir with --target, state without)" );
      ("-o", Arg.String (fun s -> output := Some s), "<file> write to this file instead of stdout");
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
  | Brs ->
      let target =
        match !target with
        | Some t -> t
        | None -> die "--emit brs needs a --target (known targets: %s)" (String.concat ", " Target.names)
      in
      die
        "building a bigraphical reactive system for %s from the IR is not implemented yet; \
         use --emit ir to see the steps it would be built from"
        (Target.to_string target)
