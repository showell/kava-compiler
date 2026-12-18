(* The ownership rules' input and output: ownership_facts.mli says what
   each is. Roc oracle: KavaOwnership.Found and KavaOwnershipTypes.Facts. *)

type append = { name : Lexer.source_position; operator : Lexer.source_position }
type take = { dot : Lexer.source_position; call : Lexer.source_position }
type held_mode = Owned | Owned_const | In_out | Lent
type held = { binding : Binding.t; name : string; mode : held_mode; owner : Ast.function_number option }

type into =
  | Returned
  | Thrown
  | Bound of Binding.t option
  | Unpacked
  | Stored
  | Own_argument of { callee : Binding.t option; number : int }
  | Printed
  | Captured

type handover = { binding : Binding.t; name : string; at : Lexer.source_position; into : into }

let is_scalar (shape : Kava_types.shape option) : bool = match shape with Some (Number | Whole _ | Boolean | Big | Union _) -> true | _ -> false

let is_unchanging (shape : Kava_types.shape option) : bool = match shape with Some shape -> Kava_types.is_value shape | None -> false

type found = {
  moves : Lexer.source_position list;
  appends : append list;
  takes : take list;
  held : held list;
  handovers : handover list;
  loans : int list;
  bare_items : int list;
}
type parameter_hold = { name : string; hold : Kava_types.hold }
type owned = { is_fixed : bool; shape : Kava_types.shape option }
type parameters = { holds : parameter_hold list; shapes : Kava_types.shape option list }

type result = { is_owned : bool; shape : Kava_types.shape option; written : string option }

type facts = {
  owned : (int, owned) Hashtbl.t;
  declared_types : (int, Kava_types.shape) Hashtbl.t;
  results : (int, result) Hashtbl.t;
  signed_shapes : (int, Kava_types.shape option list) Hashtbl.t;
  parameters : (int, parameters) Hashtbl.t;
  arguments : (int, Kava_types.hold) Hashtbl.t;
  parameter_offsets : int list;
}

let parameter_name_text (name : Check_texts.parameter_name) = match name with Named text -> text | Patterned -> ""

(* [item] added to [table] at the offset [key], which must be new: two facts
   at one offset are two nodes sharing it, a fault of kava's own, never
   one overwriting or hiding the other (what names the table). *)
let added what table key item =
  if Hashtbl.mem table key then invalid_arg (Printf.sprintf "Ownership_facts: two %s at byte %d, a fault of kava's own" what key);
  Hashtbl.add table key item

(* A table of [items] by the offset [key] gives, each key new. *)
let by_offset what key items =
  let table = Hashtbl.create 64 in
  List.iter (fun item -> added what table (key item) item) items;
  table

let facts (reader : Reader_facts.t) : facts =
  let typed_names = by_offset "typed names" (fun (typed : Reader_facts.typed_name) -> typed.name_offset) reader.typed_names in
  let signatures = by_offset "signatures" (fun (signed : Reader_facts.signature) -> signed.function_offset) reader.signatures in
  let owned = Hashtbl.create 64 in
  List.iter
    (fun (declared : Reader_facts.owned_declaration) ->
      let shape = Option.map (fun (typed : Reader_facts.typed_name) -> typed.shape) (Hashtbl.find_opt typed_names declared.name_offset) in
      added "owned declarations" owned declared.name_offset { is_fixed = declared.is_fixed; shape })
    reader.owned_declared;
  let parameters = Hashtbl.create 64 in
  List.iter
    (fun (held : Reader_facts.parameter_holds) ->
      begin
        let typed = match Hashtbl.find_opt signatures held.function_offset with Some signed -> signed.parameters | None -> [] in
        let shapes =
          Long_lists.map
            (fun (parameter : Reader_facts.signed_parameter) : Kava_types.shape option ->
              match parameter.shape with Typed typed -> Some typed.shape | Untyped -> None)
            typed
        in
        let holds =
          Long_lists.map (fun (each : Reader_facts.parameter_hold) : parameter_hold -> { name = parameter_name_text each.parameter; hold = each.hold }) held.holds
        in
        added "functions' parameter holds" parameters held.function_offset { holds; shapes }
      end)
    reader.parameter_holds;
  let arguments = Hashtbl.create 64 in
  List.iter
    (fun (held : Reader_facts.argument_hold) -> added "argument holds" arguments held.argument_offset held.hold)
    reader.argument_holds;
  let results = Hashtbl.create 64 in
  Hashtbl.iter
    (fun offset (signed : Reader_facts.signature) ->
      let shape, written =
        match signed.result with Typed_result typed -> (Some typed.shape, Some typed.written) | Void_result | Untyped_result -> (None, None)
      in
      Hashtbl.replace results offset { is_owned = false; shape; written })
    signatures;
  List.iter
    (fun offset ->
      let unknown = { is_owned = true; shape = None; written = None } in
      Hashtbl.replace results offset { (Option.value (Hashtbl.find_opt results offset) ~default:unknown) with is_owned = true })
    reader.owned_results;
  let declared_types = Hashtbl.create 64 in
  List.iter (fun (typed : Reader_facts.typed_name) -> Hashtbl.replace declared_types typed.name_offset typed.shape) reader.typed_names;
  List.iter (fun (typed : Reader_facts.typed_parameter) -> Hashtbl.replace declared_types typed.name_offset typed.shape) reader.typed_parameters;
  let signed_shapes = Hashtbl.create 64 in
  Hashtbl.iter
    (fun offset (signed : Reader_facts.signature) ->
      Hashtbl.replace signed_shapes offset
        (Long_lists.map (fun (parameter : Reader_facts.signed_parameter) -> match parameter.shape with Typed typed -> Some typed.shape | Untyped -> None) signed.parameters))
    signatures;
  { owned; declared_types; results; signed_shapes; parameters; arguments;
    parameter_offsets = Long_lists.map (fun (held : Reader_facts.parameter_holds) -> held.function_offset) reader.parameter_holds }

let owned_at facts offset = Hashtbl.find_opt facts.owned offset

let signed_shapes_at facts (position : Lexer.source_position) =
  match position.origin with Written -> Hashtbl.find_opt facts.signed_shapes position.offset | Desugared -> None

let declared_type_at facts offset = Hashtbl.find_opt facts.declared_types offset

let result_at facts (position : Lexer.source_position) =
  let unknown = { is_owned = false; shape = None; written = None } in
  match position.origin with
  | Written -> Option.value (Hashtbl.find_opt facts.results position.offset) ~default:unknown
  | Desugared -> unknown
let parameters_at facts (position : Lexer.source_position) = match position.origin with Written -> Hashtbl.find_opt facts.parameters position.offset | Desugared -> None
let argument_hold_at facts offset : Kava_types.hold = match Hashtbl.find_opt facts.arguments offset with Some hold -> hold | None -> Shared
let parameter_offsets facts = facts.parameter_offsets
