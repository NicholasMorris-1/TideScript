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
(* Small helpers for building objects                                 *)
(* ------------------------------------------------------------------ *)

(* Drop absent fields, so an optional value costs nothing in the output *)
let obj fields =
  Obj (List.filter_map (fun (k, v) -> Option.map (fun v -> (k, v)) v) fields)

let some v = Some v
let opt f = function None -> None | Some x -> Some (f x)
let strs l = Arr (List.map (fun s -> Str s) l)
