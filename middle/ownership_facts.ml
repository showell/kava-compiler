type append = { name : Source_position.t; operator : Source_position.t }
type take = { dot : Source_position.t; call : Source_position.t }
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

type handover = { binding : Binding.t; name : string; at : Source_position.t; into : into }

let is_scalar (shape : Kava_types.shape option) : bool = match shape with Some (Number | Whole _ | Boolean | Big | Union _) -> true | _ -> false

let is_unchanging (shape : Kava_types.shape option) : bool = match shape with Some shape -> Kava_types.is_value shape | None -> false

type found = {
  moves : Source_position.t list;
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

let parameter_name_text (name : Reader_facts.parameter_name) = match name with Named text -> text | Patterned -> ""

let added what table key item =
  if Hashtbl.mem table key then invalid_arg (Printf.sprintf "Ownership_facts: two %s at byte %d, a fault of kava's own" what key);
  Hashtbl.add table key item

let facts (reader : Reader_facts.t) (types : Tree_types.t) : facts =
  let parameter_shapes (signed : Typing_shapes.function_types) = Long_lists.map (fun (parameter : Typing_shapes.parameter_types) -> parameter.shape) signed.parameters in
  let owned = Hashtbl.create 64 in
  List.iter
    (fun (declared : Reader_facts.owned_declaration) ->
      added "owned declarations" owned declared.name_offset { is_fixed = declared.is_fixed; shape = Hashtbl.find_opt types.names declared.name_offset })
    reader.owned_declared;
  let parameters = Hashtbl.create 64 in
  List.iter
    (fun (held : Reader_facts.parameter_holds) ->
      begin
        let shapes = match Hashtbl.find_opt types.signatures held.function_offset with Some signed -> parameter_shapes signed | None -> [] in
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
    (fun offset (signed : Typing_shapes.function_types) ->
      let shape = match signed.result with Typed_result shape -> Some shape | Void_result | Untyped_result -> None in
      Hashtbl.replace results offset { is_owned = false; shape; written = Hashtbl.find_opt types.result_spellings offset })
    types.signatures;
  List.iter
    (fun offset ->
      let unknown = { is_owned = true; shape = None; written = None } in
      Hashtbl.replace results offset { (Option.value (Hashtbl.find_opt results offset) ~default:unknown) with is_owned = true })
    types.owned_results;
  let declared_types = Hashtbl.copy types.names in
  Hashtbl.iter (fun offset shape -> Hashtbl.replace declared_types offset shape) types.parameters;
  let signed_shapes = Hashtbl.create 64 in
  Hashtbl.iter (fun offset signed -> Hashtbl.replace signed_shapes offset (parameter_shapes signed)) types.signatures;
  { owned; declared_types; results; signed_shapes; parameters; arguments;
    parameter_offsets = Long_lists.map (fun (held : Reader_facts.parameter_holds) -> held.function_offset) reader.parameter_holds }

let owned_at facts offset = Hashtbl.find_opt facts.owned offset

let signed_shapes_at facts (position : Source_position.t) =
  match position.origin with Written -> Hashtbl.find_opt facts.signed_shapes position.offset | Desugared -> None

let declared_type_at facts offset = Hashtbl.find_opt facts.declared_types offset

let result_at facts (position : Source_position.t) =
  let unknown = { is_owned = false; shape = None; written = None } in
  match position.origin with
  | Written -> Option.value (Hashtbl.find_opt facts.results position.offset) ~default:unknown
  | Desugared -> unknown
let parameters_at facts (position : Source_position.t) = match position.origin with Written -> Hashtbl.find_opt facts.parameters position.offset | Desugared -> None
let argument_hold_at facts offset : Kava_types.hold = match Hashtbl.find_opt facts.arguments offset with Some hold -> hold | None -> Shared
let parameter_offsets facts = facts.parameter_offsets
