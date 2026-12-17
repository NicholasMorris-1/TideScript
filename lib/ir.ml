(* TideScript's intermediate representation.

   A TideScript program is a tree of expressions with protocols, named
   solutions and units. A backend wants none of that: it wants a flat,
   ordered list of atomic steps over named samples, with every protocol
   call inlined, every parameter substituted and every unit spelled out.
   That list, plus the materials it refers to, is the IR.

   The IR is deliberately backend-neutral: steps talk about samples,
   volumes and temperatures, not electrodes, fluxels or reaction vessels.
   A backend reads it and decides how to realise each step on its own
   hardware; for OpenDrop, a step becomes one or more [Experiment.op]s,
   which in turn compile to a bigraphical reactive system.

   The IR is written out as JSON ([to_json], [Json.to_string]) so the two
   halves of the compiler stay independent: the front end emits a file,
   the backend reads one. Reading the JSON back is not implemented yet.

   The lowering here is syntactic. It does not evaluate the chemistry (it
   computes no masses, concentrations or volumes after mixing); it
   records what the program asks for, in order. *)

open Types

exception Lower_error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Lower_error s)) fmt

(* ------------------------------------------------------------------ *)
(* The IR                                                             *)
(* ------------------------------------------------------------------ *)

type quantity = { value : float; units : string }

(* A declared material: what the program says it is, not what it weighs *)
type material = {
  m_id : string;
  m_kind : string; (* "peptide" | "molecule" | "solvent" *)
  m_spec : string; (* sequence, formula, or "" for a solvent *)
}

type component = { c_solute : string; c_concentration : quantity }

(* A reagent is a solution the program declares up front: the backend has
   to put it somewhere (an OpenDrop reservoir) before any step runs. *)
type reagent = {
  rg_id : string;
  rg_kind : string; (* "solution" | "aa_solution" | "neat" *)
  rg_components : component list;
  rg_solvents : string list;
  rg_amino_acid : string option; (* aa_solution only *)
  rg_neat_molecule : string option; (* neat only *)
}

(* Vessels only exist on hardware that has them; OpenDrop ignores these *)
type vessel =
  | Resin_decl of { id : string; loading_mmol_g : float; peptide : string }
  | Rv_decl of { id : string; resin : string; resin_mass_mg : float }

(* What a step acts on. Most steps act on a sample, but agitating and
   heating apply just as well to a reaction vessel, and the language lets
   either be named. *)
type subject = Sample of string | Vessel of string

type step =
  (* Bring a declared reagent or material onto the device as a sample *)
  | Load of { sample : string; source : string }
  (* Mix two samples in the given ratio into a new one *)
  | Mix_into of {
      into : string;
      inputs : (string * float) list; (* sample, equivalents *)
      volume : quantity option;
    }
  (* Combine, with no ratio and no target volume *)
  | Combine_into of { into : string; inputs : string list }
  | Transfer of { sample : string; volume : quantity; into : subject }
  | Dispense_sample of { sample : string }
  | Drain_vessel of { vessel : string }
  | Set_temperature of { subject : subject; celsius : float }
  | Set_agitation of { subject : subject; on : bool }
  | Hold of { hours : int }
  (* A protocol call's result, under the name the caller gave it *)
  | Alias of { sample : string; source : string }
  (* The program's result *)
  | Output of { sample : string }

type program = {
  target : string;
  source : string option;
  materials : material list;
  reagents : reagent list;
  vessels : vessel list;
  steps : step list;
}

(* ------------------------------------------------------------------ *)
(* Units                                                              *)
(* ------------------------------------------------------------------ *)

let conc_units = function
  | Millimolar -> "mM"
  | MgPerMl -> "mg/mL"
  | ConcUnitParam p ->
      fail "concentration unit %s is still a parameter: it should have been \
            substituted by the protocol call" p

let vol_units = function
  | Liters -> "L"
  | Milliliters -> "mL"
  | Microliters -> "uL"
  | VolumeUnitParam p ->
      fail "volume unit %s is still a parameter: it should have been \
            substituted by the protocol call" p

let quantity_of_volume v u =
  match v with
  | Volume f -> Some { value = f; units = vol_units u }
  | NoVolume -> None
  | VolumeParam p ->
      fail "volume %s is still a parameter: it should have been substituted \
            by the protocol call" p

(* ------------------------------------------------------------------ *)
(* Lowering                                                           *)
(* ------------------------------------------------------------------ *)

type state = {
  mutable materials : material list; (* all three reversed while building *)
  mutable reagents : reagent list;
  mutable vessels : vessel list;
  mutable steps : step list;
  mutable live : string list; (* samples already on the device *)
  mutable agitated : string list; (* what is being agitated right now *)
  mutable protocols : protocol ProtocolMap.t;
  mutable last_return : string option;
}

let new_state () =
  {
    materials = [];
    reagents = [];
    vessels = [];
    steps = [];
    live = [];
    agitated = [];
    protocols = ProtocolMap.empty;
    last_return = None;
  }

let emit st s = st.steps <- s :: st.steps
let is_reagent st name = List.exists (fun r -> r.rg_id = name) st.reagents
let is_material st name = List.exists (fun m -> m.m_id = name) st.materials

let is_vessel st name =
  List.exists
    (function Resin_decl r -> r.id = name | Rv_decl r -> r.id = name)
    st.vessels

let produce st name = if not (List.mem name st.live) then st.live <- name :: st.live

(* A sample comes from an earlier step, or from loading something the
   program declared: a solution, or a material used as it comes (a solvent
   for a wash). The first mention of a declared thing loads it. *)
let use st name =
  if not (List.mem name st.live) then
    if is_reagent st name || is_material st name then (
      emit st (Load { sample = name; source = name });
      produce st name)
    else fail "sample %s is used before it is declared or produced" name;
  name

(* Agitating, heating and adding apply to a sample or to a vessel *)
let subject st name =
  if List.mem name st.live then Sample name
  else if is_vessel st name then Vessel name
  else Sample (use st name)

let rec components_of = function
  | EmptySollist -> []
  | Sollist (s, conc, cu, rest) ->
      { c_solute = s; c_concentration = { value = conc; units = conc_units cu } }
      :: components_of rest

let rec solvents_of = function
  | EmptySolvnlist -> []
  | Solvnlist (s, rest) -> s :: solvents_of rest

let reagent st r = st.reagents <- r :: st.reagents

let solution_reagent id sollist solvnlist =
  {
    rg_id = id;
    rg_kind = "solution";
    rg_components = components_of sollist;
    rg_solvents = solvents_of solvnlist;
    rg_amino_acid = None;
    rg_neat_molecule = None;
  }

(* Inline a protocol call: bind the arguments to the parameters and
   rename the protocol's own variables apart, exactly as the interpreter
   does, then lower the resulting expression in place of the call. *)
let inline st name args =
  let p =
    match ProtocolMap.find_opt name st.protocols with
    | Some p -> p
    | None -> fail "protocol %s is called before it is declared" name
  in
  let bound = Functions.bind_params_with_args_in_protocol p args in
  Functions.alpha_convert (Functions.free_vars bound.expressions) bound.expressions

(* [top] is false inside an inlined protocol body, where [return] names the
   call's result rather than the program's output. *)
let rec lower st ~top (e : expression) =
  match e with
  | Sequence (e1, e2) ->
      lower st ~top e1;
      lower st ~top e2
  | Addpeptide (id, sequence) ->
      st.materials <- { m_id = id; m_kind = "peptide"; m_spec = sequence } :: st.materials
  | Addmolecule (id, formula) ->
      st.materials <- { m_id = id; m_kind = "molecule"; m_spec = formula } :: st.materials
  | Solvent id ->
      st.materials <- { m_id = id; m_kind = "solvent"; m_spec = "" } :: st.materials
  | Solution (id, sollist, solvnlist) -> reagent st (solution_reagent id sollist solvnlist)
  | AASolution (id, aa, sollist, solvnlist) ->
      reagent st
        {
          (solution_reagent id sollist solvnlist) with
          rg_kind = "aa_solution";
          rg_amino_acid = Some (String.make 1 aa);
        }
  | Neat (id, molecule) ->
      reagent st
        {
          rg_id = id;
          rg_kind = "neat";
          rg_components = [];
          rg_solvents = [];
          rg_amino_acid = None;
          rg_neat_molecule = Some molecule;
        }
  | AddResin (id, loading, peptide) ->
      st.vessels <- Resin_decl { id; loading_mmol_g = loading; peptide } :: st.vessels
  | AddRV (id, resin, mass) ->
      st.vessels <- Rv_decl { id; resin; resin_mass_mg = mass } :: st.vessels
  | Mix (into, a, b, eq_a, eq_b, v, u) ->
      let a = use st a and b = use st b in
      emit st
        (Mix_into { into; inputs = [ (a, eq_a); (b, eq_b) ]; volume = quantity_of_volume v u });
      produce st into
  | Combine (into, a, b) ->
      let a = use st a and b = use st b in
      emit st (Combine_into { into; inputs = [ a; b ] });
      produce st into
  | AddTo (sample, v, u, target) ->
      let sample = use st sample in
      let volume =
        match quantity_of_volume v u with
        | Some q -> q
        | None -> fail "adding %s to %s needs a volume" sample target
      in
      emit st (Transfer { sample; volume; into = subject st target })
  | Drain vessel ->
      if not (is_vessel st vessel) then
        fail "%s is drained but is not a declared vessel" vessel;
      emit st (Drain_vessel { vessel })
  | Dispense sample -> emit st (Dispense_sample { sample = use st sample })
  | ChangeTemp (name, celsius) ->
      emit st (Set_temperature { subject = subject st name; celsius })
  (* [agitate x] toggles, as the interpreter does: shaking a vessel and
     then shaking it again means start, then stop. The IR says which, so a
     backend never has to track it. *)
  | Agitate name ->
      let s = subject st name in
      let on = not (List.mem name st.agitated) in
      st.agitated <-
        (if on then name :: st.agitated else List.filter (( <> ) name) st.agitated);
      emit st (Set_agitation { subject = s; on })
  | Deagitate name ->
      let s = subject st name in
      st.agitated <- List.filter (( <> ) name) st.agitated;
      emit st (Set_agitation { subject = s; on = false })
  | Wait hours -> emit st (Hold { hours })
  | Return sample ->
      let sample = use st sample in
      st.last_return <- Some sample;
      if top then emit st (Output { sample })
  | Protocol (name, returntype, arglist, body) ->
      st.protocols <-
        Functions.add_protocol (Functions.create_protocol name returntype arglist body)
          st.protocols
  | Call (name, args) | Call_void (name, args) | Call_2 (name, args) ->
      lower st ~top:false (inline st name args)
  | Call_solution (into, name, args) | Call_solution_2 (into, name, args) ->
      st.last_return <- None;
      lower st ~top:false (inline st name args);
      (match st.last_return with
      | Some source ->
          emit st (Alias { sample = into; source });
          produce st into
      | None -> fail "protocol %s returns no solution, but %s expects one" name into)
  | Print -> ()
  | Molsolution _ | CalculateAverageMass _ | GenerateSmiles _ | FindLocation _ ->
      fail "this expression has no IR form yet"

let of_expression ?source ~target (e : expression) : program =
  let st = new_state () in
  lower st ~top:true e;
  {
    target;
    source;
    materials = List.rev st.materials;
    reagents = List.rev st.reagents;
    vessels = List.rev st.vessels;
    steps = List.rev st.steps;
  }

(* ------------------------------------------------------------------ *)
(* JSON                                                               *)
(* ------------------------------------------------------------------ *)

let version = "0.1"

let json_of_quantity q = Json.Obj [ ("value", Json.Float q.value); ("unit", Json.Str q.units) ]

let json_of_material m =
  Json.obj
    [
      ("id", Some (Json.Str m.m_id));
      ("kind", Some (Json.Str m.m_kind));
      ( (match m.m_kind with "peptide" -> "sequence" | _ -> "formula"),
        (if m.m_spec = "" then None else Some (Json.Str m.m_spec)) );
    ]

let json_of_component c =
  Json.Obj
    [ ("solute", Json.Str c.c_solute); ("concentration", json_of_quantity c.c_concentration) ]

let json_of_reagent r =
  Json.obj
    [
      ("id", Some (Json.Str r.rg_id));
      ("kind", Some (Json.Str r.rg_kind));
      ( "components",
        if r.rg_components = [] then None
        else Some (Json.Arr (List.map json_of_component r.rg_components)) );
      ("solvents", if r.rg_solvents = [] then None else Some (Json.strs r.rg_solvents));
      ("amino_acid", Json.opt (fun s -> Json.Str s) r.rg_amino_acid);
      ("molecule", Json.opt (fun s -> Json.Str s) r.rg_neat_molecule);
    ]

let json_of_vessel = function
  | Resin_decl r ->
      Json.Obj
        [
          ("id", Json.Str r.id);
          ("kind", Json.Str "resin");
          ("loading", json_of_quantity { value = r.loading_mmol_g; units = "mmol/g" });
          ("peptide", Json.Str r.peptide);
        ]
  | Rv_decl r ->
      Json.Obj
        [
          ("id", Json.Str r.id);
          ("kind", Json.Str "reaction_vessel");
          ("resin", Json.Str r.resin);
          ("resin_mass", json_of_quantity { value = r.resin_mass_mg; units = "mg" });
        ]

(* A sample is the ordinary case; a vessel is marked, so a reader never
   has to look the name up to know which it is *)
let json_of_subject key = function
  | Sample s -> [ (key, Json.some (Json.Str s)) ]
  | Vessel v ->
      [ (key, Json.some (Json.Str v)); (key ^ "_kind", Json.some (Json.Str "vessel")) ]

let json_of_step index s =
  let base op fields = Json.obj (("step", Some (Json.Int index)) :: ("op", Some (Json.Str op)) :: fields) in
  match s with
  | Load l -> base "load" [ ("sample", Json.some (Json.Str l.sample)); ("source", Json.some (Json.Str l.source)) ]
  | Mix_into m ->
      base "mix"
        [
          ("into", Json.some (Json.Str m.into));
          ( "inputs",
            Json.some
              (Json.Arr
                 (List.map
                    (fun (sample, eq) ->
                      Json.Obj [ ("sample", Json.Str sample); ("equivalents", Json.Float eq) ])
                    m.inputs)) );
          ("volume", Json.opt json_of_quantity m.volume);
        ]
  | Combine_into c ->
      base "combine"
        [ ("into", Json.some (Json.Str c.into)); ("inputs", Json.some (Json.strs c.inputs)) ]
  | Transfer t ->
      base "transfer"
        ([
           ("sample", Json.some (Json.Str t.sample));
           ("volume", Json.some (json_of_quantity t.volume));
         ]
        @ json_of_subject "into" t.into)
  | Dispense_sample d -> base "dispense" [ ("sample", Json.some (Json.Str d.sample)) ]
  | Drain_vessel d -> base "drain" [ ("vessel", Json.some (Json.Str d.vessel)) ]
  | Set_temperature t ->
      base "set_temperature"
        (json_of_subject "subject" t.subject
        @ [ ("temperature", Json.some (json_of_quantity { value = t.celsius; units = "C" })) ])
  | Set_agitation a ->
      base "agitate" (json_of_subject "subject" a.subject @ [ ("on", Json.some (Json.Bool a.on)) ])
  | Hold h ->
      base "hold"
        [ ("duration", Json.some (json_of_quantity { value = float_of_int h.hours; units = "h" })) ]
  | Alias a ->
      base "alias"
        [ ("sample", Json.some (Json.Str a.sample)); ("source", Json.some (Json.Str a.source)) ]
  | Output o -> base "output" [ ("sample", Json.some (Json.Str o.sample)) ]

let to_json (p : program) : Json.t =
  Json.obj
    [
      ("tidescript_ir", Json.some (Json.Str version));
      ("target", Json.some (Json.Str p.target));
      ("source", Json.opt (fun s -> Json.Str s) p.source);
      ("materials", Json.some (Json.Arr (List.map json_of_material p.materials)));
      ("reagents", Json.some (Json.Arr (List.map json_of_reagent p.reagents)));
      ("vessels", if p.vessels = [] then None else Some (Json.Arr (List.map json_of_vessel p.vessels)));
      ("steps", Json.some (Json.Arr (List.mapi json_of_step p.steps)));
    ]

let to_string p = Json.to_string (to_json p)

(* ------------------------------------------------------------------ *)
(* Reading the IR back                                                *)
(* ------------------------------------------------------------------ *)

exception Read_error of string

let bad fmt = Printf.ksprintf (fun s -> raise (Read_error s)) fmt

let field key j =
  match Json.member key j with Some v -> v | None -> bad "this object has no %s" key

let str key j =
  match Json.to_string_opt (field key j) with Some s -> s | None -> bad "%s is not a string" key

let num key j =
  match Json.to_float_opt (field key j) with Some f -> f | None -> bad "%s is not a number" key

let items key j =
  match Json.member key j with
  | None -> []
  | Some v -> (
      match Json.to_list_opt v with Some l -> l | None -> bad "%s is not a list" key)

let optional key j f = Option.map f (Json.member key j)
let str_of j = match Json.to_string_opt j with Some s -> s | None -> bad "expected a string"

let quantity_of j =
  { value = num "value" j; units = (match Json.member "unit" j with
                                   | Some u -> str_of u
                                   | None -> bad "a quantity has no unit") }

let material_of j =
  let kind = str "kind" j in
  {
    m_id = str "id" j;
    m_kind = kind;
    m_spec =
      (match Json.member (if kind = "peptide" then "sequence" else "formula") j with
      | Some v -> str_of v
      | None -> "");
  }

let component_of j =
  { c_solute = str "solute" j; c_concentration = quantity_of (field "concentration" j) }

let reagent_of j =
  {
    rg_id = str "id" j;
    rg_kind = str "kind" j;
    rg_components = List.map component_of (items "components" j);
    rg_solvents = List.map str_of (items "solvents" j);
    rg_amino_acid = optional "amino_acid" j str_of;
    rg_neat_molecule = optional "molecule" j str_of;
  }

let vessel_of j =
  match str "kind" j with
  | "resin" ->
      Resin_decl
        {
          id = str "id" j;
          loading_mmol_g = (quantity_of (field "loading" j)).value;
          peptide = str "peptide" j;
        }
  | "reaction_vessel" ->
      Rv_decl
        {
          id = str "id" j;
          resin = str "resin" j;
          resin_mass_mg = (quantity_of (field "resin_mass" j)).value;
        }
  | k -> bad "unknown vessel kind %s" k

(* A subject is a sample unless it is marked as a vessel *)
let subject_of key j =
  let name = str key j in
  match Json.member (key ^ "_kind") j with
  | Some k when str_of k = "vessel" -> Vessel name
  | _ -> Sample name

let step_of j =
  match str "op" j with
  | "load" -> Load { sample = str "sample" j; source = str "source" j }
  | "mix" ->
      Mix_into
        {
          into = str "into" j;
          inputs =
            List.map (fun i -> (str "sample" i, num "equivalents" i)) (items "inputs" j);
          volume = optional "volume" j quantity_of;
        }
  | "combine" -> Combine_into { into = str "into" j; inputs = List.map str_of (items "inputs" j) }
  | "transfer" ->
      Transfer
        {
          sample = str "sample" j;
          volume = quantity_of (field "volume" j);
          into = subject_of "into" j;
        }
  | "dispense" -> Dispense_sample { sample = str "sample" j }
  | "drain" -> Drain_vessel { vessel = str "vessel" j }
  | "set_temperature" ->
      Set_temperature
        { subject = subject_of "subject" j; celsius = (quantity_of (field "temperature" j)).value }
  | "agitate" ->
      Set_agitation
        {
          subject = subject_of "subject" j;
          on =
            (match Json.to_bool_opt (field "on" j) with
            | Some b -> b
            | None -> bad "agitate: on is not a boolean");
        }
  | "hold" -> Hold { hours = int_of_float (quantity_of (field "duration" j)).value }
  | "alias" -> Alias { sample = str "sample" j; source = str "source" j }
  | "output" -> Output { sample = str "sample" j }
  | op -> bad "unknown step %s" op

let of_json (j : Json.t) : program =
  (match Json.member "tidescript_ir" j with
  | Some v ->
      let v = str_of v in
      if v <> version then
        bad "this IR is version %s, but this compiler reads version %s" v version
  | None -> bad "this is not a TideScript IR: it has no tidescript_ir field");
  {
    target = str "target" j;
    source = optional "source" j str_of;
    materials = List.map material_of (items "materials" j);
    reagents = List.map reagent_of (items "reagents" j);
    vessels = List.map vessel_of (items "vessels" j);
    steps = List.map step_of (items "steps" j);
  }

let of_string s = of_json (Json.of_string s)
let of_file path = of_json (Json.of_file path)
