(* The hardware backends the compiler can target.

   The IR ([Ir]) is backend-neutral; a target says which backend reads it.
   OpenDrop is the only one so far: its reader, which turns the IR into
   an [Opendrop_bigraph.Experiment.t] and from there into a bigraphical
   reactive system, is not written yet. *)

type t = Opendrop

let all = [ Opendrop ]
let to_string = function Opendrop -> "opendrop"
let names = List.map to_string all

let of_string s =
  List.find_opt (fun t -> to_string t = String.lowercase_ascii s) all

(* What a target can do today. [false] means --emit brs is refused for it
   with a clear message rather than a crash. *)
let has_brs_backend = function Opendrop -> false
