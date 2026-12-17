(* A minimal JSON value type and printer.

   The IR is written out as JSON so that a backend can read it back as a
   plain data file: nothing in [Ir] depends on the bigraph library, and
   nothing in a backend needs to depend on the TideScript front end.

   Only printing is implemented here. Reading JSON back (for the backend
   that turns the IR into a bigraphical reactive system) is not written
   yet; when it is, it belongs in this module as [of_string]. *)

type t =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | Str of string
  | Arr of t list
  | Obj of (string * t) list

(* ------------------------------------------------------------------ *)
(* Printing                                                           *)
(* ------------------------------------------------------------------ *)

let escape s =
  let b = Buffer.create (String.length s + 2) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c when Char.code c < 0x20 ->
          Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

(* JSON has no separate integer type, but a float still has to look like a
   number: [string_of_float 2.] gives "2.", which is not valid JSON. *)
let float_to_string f =
  if Float.is_integer f && Float.abs f < 1e16 then Printf.sprintf "%.1f" f
  else
    let s = Printf.sprintf "%.12g" f in
    if String.exists (fun c -> c = '.' || c = 'e' || c = 'n') s then s
    else s ^ ".0"

let rec compact buf = function
  | Null -> Buffer.add_string buf "null"
  | Bool b -> Buffer.add_string buf (if b then "true" else "false")
  | Int i -> Buffer.add_string buf (string_of_int i)
  | Float f -> Buffer.add_string buf (float_to_string f)
  | Str s ->
      Buffer.add_char buf '"';
      Buffer.add_string buf (escape s);
      Buffer.add_char buf '"'
  | Arr items ->
      Buffer.add_char buf '[';
      List.iteri
        (fun i v ->
          if i > 0 then Buffer.add_string buf ", ";
          compact buf v)
        items;
      Buffer.add_char buf ']'
  | Obj fields ->
      Buffer.add_char buf '{';
      List.iteri
        (fun i (k, v) ->
          if i > 0 then Buffer.add_string buf ", ";
          Buffer.add_char buf '"';
          Buffer.add_string buf (escape k);
          Buffer.add_string buf "\": ";
          compact buf v)
        fields;
      Buffer.add_char buf '}'

let to_compact_string v =
  let buf = Buffer.create 256 in
  compact buf v;
  Buffer.contents buf

(* Pretty printing: anything that fits on one line within [width] is kept
   on one line, so a step reads as a single row and the program as a list
   of them. *)
let to_string ?(width = 84) v =
  let buf = Buffer.create 4096 in
  let pad n = Buffer.add_string buf (String.make n ' ') in
  (* [indent] is where a broken line starts; [col] is how much of this line
     is already used, which is what decides whether to break at all. *)
  let rec go ~indent ~col v =
    if col + String.length (to_compact_string v) <= width then
      Buffer.add_string buf (to_compact_string v)
    else
      let child = indent + 2 in
      match v with
      | Arr [] -> Buffer.add_string buf "[]"
      | Arr items ->
          Buffer.add_string buf "[\n";
          List.iteri
            (fun i item ->
              if i > 0 then Buffer.add_string buf ",\n";
              pad child;
              go ~indent:child ~col:child item)
            items;
          Buffer.add_char buf '\n';
          pad indent;
          Buffer.add_char buf ']'
      | Obj [] -> Buffer.add_string buf "{}"
      | Obj fields ->
          Buffer.add_string buf "{\n";
          List.iteri
            (fun i (k, value) ->
              if i > 0 then Buffer.add_string buf ",\n";
              pad child;
              Buffer.add_char buf '"';
              Buffer.add_string buf (escape k);
              Buffer.add_string buf "\": ";
              go ~indent:child ~col:(child + String.length k + 4) value)
            fields;
          Buffer.add_char buf '\n';
          pad indent;
          Buffer.add_char buf '}'
      | scalar -> compact buf scalar
  in
  go ~indent:0 ~col:0 v;
  Buffer.contents buf

(* ------------------------------------------------------------------ *)
(* Reading                                                            *)
(* ------------------------------------------------------------------ *)

exception Parse_error of string

let of_string (s : string) : t =
  let n = String.length s in
  let pos = ref 0 in
  let fail fmt =
    Printf.ksprintf (fun msg -> raise (Parse_error (Printf.sprintf "%s at byte %d" msg !pos))) fmt
  in
  let peek () = if !pos < n then Some s.[!pos] else None in
  let advance () = incr pos in
  let rec skip_space () =
    match peek () with
    | Some (' ' | '\t' | '\n' | '\r') ->
        advance ();
        skip_space ()
    | _ -> ()
  in
  let literal word value =
    let len = String.length word in
    if !pos + len <= n && String.sub s !pos len = word then (
      pos := !pos + len;
      value)
    else fail "expected %s" word
  in
  let expect c =
    skip_space ();
    match peek () with
    | Some c' when c' = c -> advance ()
    | Some c' -> fail "expected %c but found %c" c c'
    | None -> fail "expected %c but the text ended" c
  in
  (* \uXXXX, encoded as UTF-8. A surrogate pair is read as one character. *)
  let read_escaped_unicode () =
    let hex4 () =
      if !pos + 4 > n then fail "incomplete \\u escape";
      let h = String.sub s !pos 4 in
      pos := !pos + 4;
      match int_of_string_opt ("0x" ^ h) with
      | Some v -> v
      | None -> fail "bad \\u escape %s" h
    in
    let code = hex4 () in
    if code >= 0xD800 && code <= 0xDBFF && !pos + 2 <= n && s.[!pos] = '\\' && s.[!pos + 1] = 'u'
    then (
      pos := !pos + 2;
      let low = hex4 () in
      if low >= 0xDC00 && low <= 0xDFFF then
        0x10000 + ((code - 0xD800) * 0x400) + (low - 0xDC00)
      else fail "bad surrogate pair")
    else code
  in
  let utf8 buf code =
    let add c = Buffer.add_char buf (Char.chr c) in
    if code < 0x80 then add code
    else if code < 0x800 then (
      add (0xC0 lor (code lsr 6));
      add (0x80 lor (code land 0x3F)))
    else if code < 0x10000 then (
      add (0xE0 lor (code lsr 12));
      add (0x80 lor ((code lsr 6) land 0x3F));
      add (0x80 lor (code land 0x3F)))
    else (
      add (0xF0 lor (code lsr 18));
      add (0x80 lor ((code lsr 12) land 0x3F));
      add (0x80 lor ((code lsr 6) land 0x3F));
      add (0x80 lor (code land 0x3F)))
  in
  let read_string () =
    expect '"';
    let buf = Buffer.create 16 in
    let rec go () =
      match peek () with
      | None -> fail "the text ended inside a string"
      | Some '"' -> advance ()
      | Some '\\' -> (
          advance ();
          match peek () with
          | None -> fail "the text ended inside an escape"
          | Some c ->
              advance ();
              (match c with
              | '"' -> Buffer.add_char buf '"'
              | '\\' -> Buffer.add_char buf '\\'
              | '/' -> Buffer.add_char buf '/'
              | 'b' -> Buffer.add_char buf '\b'
              | 'f' -> Buffer.add_char buf '\012'
              | 'n' -> Buffer.add_char buf '\n'
              | 'r' -> Buffer.add_char buf '\r'
              | 't' -> Buffer.add_char buf '\t'
              | 'u' -> utf8 buf (read_escaped_unicode ())
              | c -> fail "unknown escape \\%c" c);
              go ())
      | Some c ->
          advance ();
          Buffer.add_char buf c;
          go ()
    in
    go ();
    Buffer.contents buf
  in
  let read_number () =
    let start = !pos in
    let digits () =
      match peek () with
      | Some ('-' | '+') -> advance ()
      | _ -> ();
      let rec go () =
        match peek () with
        | Some c when (c >= '0' && c <= '9') ->
            advance ();
            go ()
        | _ -> ()
      in
      go ()
    in
    digits ();
    let is_float = ref false in
    (match peek () with
    | Some '.' ->
        is_float := true;
        advance ();
        digits ()
    | _ -> ());
    (match peek () with
    | Some ('e' | 'E') ->
        is_float := true;
        advance ();
        digits ()
    | _ -> ());
    let text = String.sub s start (!pos - start) in
    if text = "" then fail "expected a number";
    if !is_float then
      match float_of_string_opt text with
      | Some f -> Float f
      | None -> fail "bad number %s" text
    else
      match int_of_string_opt text with
      | Some i -> Int i
      | None -> (
          match float_of_string_opt text with
          | Some f -> Float f
          | None -> fail "bad number %s" text)
  in
  let rec read_value () =
    skip_space ();
    match peek () with
    | None -> fail "the text ended where a value was expected"
    | Some '"' -> Str (read_string ())
    | Some '{' -> read_object ()
    | Some '[' -> read_array ()
    | Some 't' -> literal "true" (Bool true)
    | Some 'f' -> literal "false" (Bool false)
    | Some 'n' -> literal "null" Null
    | Some _ -> read_number ()
  and read_object () =
    expect '{';
    skip_space ();
    match peek () with
    | Some '}' ->
        advance ();
        Obj []
    | _ ->
        let rec fields acc =
          skip_space ();
          let key = read_string () in
          expect ':';
          let value = read_value () in
          let acc = (key, value) :: acc in
          skip_space ();
          match peek () with
          | Some ',' ->
              advance ();
              fields acc
          | Some '}' ->
              advance ();
              Obj (List.rev acc)
          | Some c -> fail "expected , or } but found %c" c
          | None -> fail "the text ended inside an object"
        in
        fields []
  and read_array () =
    expect '[';
    skip_space ();
    match peek () with
    | Some ']' ->
        advance ();
        Arr []
    | _ ->
        let rec items acc =
          let value = read_value () in
          let acc = value :: acc in
          skip_space ();
          match peek () with
          | Some ',' ->
              advance ();
              items acc
          | Some ']' ->
              advance ();
              Arr (List.rev acc)
          | Some c -> fail "expected , or ] but found %c" c
          | None -> fail "the text ended inside an array"
        in
        items []
  in
  let v = read_value () in
  skip_space ();
  if !pos <> n then fail "unexpected text after the value";
  v

let of_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () -> of_string (really_input_string ic (in_channel_length ic)))

(* ------------------------------------------------------------------ *)
(* Looking things up                                                  *)
(* ------------------------------------------------------------------ *)

let member key = function Obj fields -> List.assoc_opt key fields | _ -> None
let to_string_opt = function Str s -> Some s | _ -> None
let to_int_opt = function Int i -> Some i | Float f -> Some (int_of_float f) | _ -> None
let to_float_opt = function Float f -> Some f | Int i -> Some (float_of_int i) | _ -> None
let to_bool_opt = function Bool b -> Some b | _ -> None
let to_list_opt = function Arr l -> Some l | _ -> None

(* ------------------------------------------------------------------ *)
(* Small helpers for building objects                                 *)
(* ------------------------------------------------------------------ *)

(* Drop absent fields, so an optional value costs nothing in the output *)
let obj fields =
  Obj (List.filter_map (fun (k, v) -> Option.map (fun v -> (k, v)) v) fields)

let some v = Some v
let opt f = function None -> None | Some x -> Some (f x)
let strs l = Arr (List.map (fun s -> Str s) l)
