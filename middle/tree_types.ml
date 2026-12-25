type mention = { shape : Kava_types.shape; offset : int }

type parameter_hold = { name : string; hold : Kava_types.hold }

type held_function = { function_offset : int; holds : parameter_hold list }

type owned_declaration = { name_offset : int; is_fixed : bool }

type t = {
  aliases : Type_aliases.t;
  names : (int, Kava_types.shape) Hashtbl.t;
  parameters : (int, Kava_types.shape) Hashtbl.t;
  signatures : (int, Typing_shapes.function_types) Hashtbl.t;
  result_spellings : (int, string) Hashtbl.t;
  owned_results : int list;
  mentions : mention list;
  parameter_holds : held_function list;
  owned_declared : owned_declaration list;
  argument_holds : (int * Kava_types.hold) list;
}

let written_shape t (written : Written_type.t) =
  match Type_aliases.shape t.aliases written with
  | Ok shape -> shape
  | Error (misnamed : Written_shapes.misnamed) -> invalid_arg (Printf.sprintf "Tree_types: at byte %d, %s, which the reader refuses: a fault of kava's own" misnamed.position.offset misnamed.why)

let signature_types (signature : Reader_facts.signature) : Typing_shapes.function_types =
  { name = None;
    parameters =
      Long_lists.map
        (fun (parameter : Reader_facts.signed_parameter) : Typing_shapes.parameter_types ->
          { name = (match parameter.name with Named name -> name | Patterned -> "");
            shape = (match parameter.shape with Typed typed -> Some typed.shape | Untyped -> None);
            is_rest = parameter.is_rest })
        signature.parameters;
    result = (match signature.result with Typed_result typed -> Typed_result typed.shape | Void_result -> Void_result | Untyped_result -> Untyped_result) }

let is_written (position : Source_position.t) : bool = position.origin = Written

let added what table key item =
  if Hashtbl.mem table key then invalid_arg (Printf.sprintf "Tree_types: two %s at byte %d, a fault of kava's own" what key);
  Hashtbl.replace table key item

let function_types t (definition : 'name Ast.function_shape) : Typing_shapes.function_types option =
  let typed = Option.map (written_shape t) in
  let each (parameter : Ast.parameter) : Typing_shapes.parameter_types option =
    match parameter with
    | Named_parameter { name; position; written; _ } -> if is_written position then Some { name; shape = typed written; is_rest = false } else None
    | Destructured_parameter { written; _ } -> Some { name = ""; shape = typed written; is_rest = false }
  in
  let rest : Typing_shapes.parameter_types list =
    match definition.parameters.rest with
    | Some (Named_rest { name; position; written; _ }) when is_written position -> [ { name; shape = typed written; is_rest = true } ]
    | Some (Named_rest _) | None -> []
    | Some (Destructured_rest { written; _ }) -> [ { name = ""; shape = typed written; is_rest = true } ]
  in
  let parameters = Long_lists.append (List.filter_map each definition.parameters.each) rest in
  let result : Typing_shapes.result_type =
    match definition.result with Unsaid -> Untyped_result | Void_said -> Void_result | Typed_said written -> Typed_result (written_shape t written)
  in
  let is_said : bool = match result with Untyped_result -> false | Typed_result _ | Void_result -> true in
  if is_said || List.exists (fun (parameter : Typing_shapes.parameter_types) -> parameter.shape <> None) parameters then Some { name = None; parameters; result } else None

let kava_hold (hold : Ast.parameter_hold option) : Kava_types.hold =
  match hold with Some Own -> Owned | Some Lent -> Lent | Some Inout -> In_out | None -> Shared

let parameter_holds (parameters : Ast.parameters) : parameter_hold list =
  let owned_or_shared owned : Kava_types.hold = if owned then Owned else Shared in
  let each (parameter : Ast.parameter) : parameter_hold =
    match parameter with
    | Named_parameter { name; hold; _ } -> { name; hold = kava_hold hold }
    | Destructured_parameter { owned; _ } -> { name = ""; hold = owned_or_shared owned }
  in
  let rest : parameter_hold list =
    match parameters.rest with
    | Some (Named_rest { name; hold; _ }) -> [ { name; hold = kava_hold hold } ]
    | Some (Destructured_rest { owned; _ }) -> [ { name = ""; hold = owned_or_shared owned } ]
    | None -> []
  in
  Long_lists.append (Long_lists.map each parameters.each) rest

let of_program (reader : Reader_facts.t) (resolved : Resolve.resolved_program) : t =
  let t =
    { aliases = reader.aliases; names = Hashtbl.create 64; parameters = Hashtbl.create 64; signatures = Hashtbl.create 64; result_spellings = Hashtbl.create 16;
      owned_results = []; mentions = []; parameter_holds = []; owned_declared = []; argument_holds = [] }
  in
  let mentions = ref [] and owned = ref [] and held = ref [] and owned_declared = ref [] and handed = ref [] in
  let held_at (at : Source_position.t) hold = handed := (at.offset, hold) :: !handed in
  let handed_value (value : Ast.value option) = match value with Some (Handed_value (Name (_, _, at))) -> held_at at Kava_types.Owned | _ -> () in
  let argument_held (argument : Ast.argument) =
    match argument with
    | Handed_argument (Name (_, _, at)) -> held_at at Kava_types.Owned
    | Inout_argument (Name (_, _, at)) -> held_at at Kava_types.In_out
    | Lent_argument { at; _ } -> held_at at Kava_types.Lent
    | Single _ | Spread _ | Handed_argument _ | Inout_argument _ -> ()
  in
  let parameter_defaults (parameters : Ast.parameters) =
    List.iter (fun (parameter : Ast.parameter) -> match parameter with Named_parameter { default; _ } | Destructured_parameter { default; _ } -> handed_value default) parameters.each
  in
  let mention offset shape = mentions := { shape; offset } :: !mentions in
  let name_typed offset shape =
    added "typed names" t.names offset shape;
    mention offset shape
  in
  let signed offset (types : Typing_shapes.function_types) =
    added "signatures" t.signatures offset types;
    List.iter (fun (parameter : Typing_shapes.parameter_types) -> Option.iter (mention offset) parameter.shape) types.parameters;
    match types.result with Typed_result shape -> mention offset shape | Void_result | Untyped_result -> ()
  in
  let parameter_typed (position : Source_position.t) written =
    match written with Some typed when is_written position -> added "typed parameters" t.parameters position.offset (written_shape t typed) | _ -> ()
  in
  let definition_met : 'name. 'name Ast.function_shape -> unit =
   fun definition ->
    parameter_defaults definition.parameters;
    if is_written definition.position then begin
      let offset = definition.position.offset in
      List.iter
        (fun (parameter : Ast.parameter) -> match parameter with Named_parameter { position; written; _ } -> parameter_typed position written | Destructured_parameter _ -> ())
        definition.parameters.each;
      (match definition.parameters.rest with Some (Named_rest { position; written; _ }) -> parameter_typed position written | Some (Destructured_rest _) | None -> ());
      Option.iter (signed offset) (function_types t definition);
      let holds = parameter_holds definition.parameters in
      if List.exists (fun (each : parameter_hold) -> each.hold <> Shared) holds then held := { function_offset = offset; holds } :: !held;
      match definition.result with
      | Typed_said written ->
        Hashtbl.replace t.result_spellings offset (Ast_lines.written_text written);
        if written.hold = Some Own_type then owned := offset :: !owned
      | Unsaid | Void_said -> ()
    end
  in
  let bound (pattern : Ast.pattern) written =
    match (pattern, written) with Leaf (To_name (_, _, at)), Some typed when is_written at -> name_typed at.offset (written_shape t typed) | _ -> ()
  in
  Tree_nodes.iter
    (fun node ->
      match node with
      | A_statement ((Declare _ | Declare_owned _) as declaring) ->
        (match declaring with Declare_owned owned -> owned_declared := { name_offset = owned.position.offset; is_fixed = owned.binding = Const } :: !owned_declared | _ -> ());
        let declarators = Ast.declarators declaring in List.iter (fun (declarator : Ast.declarator) -> bound declarator.pattern declarator.written; handed_value declarator.init) declarators
      | A_write (Assign { value; _ }) | A_write (Destructure (_, value, _)) -> handed_value (Some value)
      | An_expression (Call { arguments; _ } | Optional_call { arguments; _ }) -> List.iter argument_held arguments
      | A_pattern (Array_pattern (items, _)) -> List.iter (fun (item : Ast.array_item) -> match item with Item d -> handed_value d.default | Hole -> ()) items
      | A_pattern (Object_pattern (properties, _)) -> List.iter (fun (property : Ast.property_pattern) -> handed_value property.value.default) properties
      | A_statement (For_of loop) -> bound loop.pattern loop.written
      | An_expression (Function definition) -> definition_met definition
      | A_statement (Function_declaration { definition; _ }) -> definition_met definition
      | _ -> ())
    (Ast.program_statements resolved.tree);
  List.iter (fun (typed : Reader_facts.typed_name) -> name_typed typed.name_offset typed.shape) reader.typed_names;
  List.iter (fun (typed : Reader_facts.typed_parameter) -> added "typed parameters" t.parameters typed.name_offset typed.shape) reader.typed_parameters;
  List.iter (fun (signature : Reader_facts.signature) -> signed signature.function_offset (signature_types signature)) reader.signatures;
  let by_offset (one : mention) (other : mention) = Int.compare one.offset other.offset in
  { t with
    owned_results = List.sort_uniq Int.compare (Long_lists.append !owned reader.owned_results);
    mentions = List.stable_sort by_offset (List.rev !mentions);
    owned_declared = List.rev !owned_declared;
    argument_holds = List.rev !handed;
    parameter_holds = List.sort (fun (one : held_function) (other : held_function) -> Int.compare one.function_offset other.function_offset) !held }
