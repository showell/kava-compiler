open Ownership_paths

let scope base names : scope = { base; count = List.length names }

let shared_hold name : Ownership_facts.parameter_hold = { name; hold = Shared }

let owned_declared ~name ~slot ~(at : Source_position.t) ~count ~(init : Ast.expression option) (flow : flow) =
  match Ownership_facts.owned_at (facts flow.walk) at.offset with
  | None -> flow
  | Some fact ->
    if count > 1 then Ownership_names.refuse at "`own let` and `own const` declare one name";
    let mode = if fact.is_fixed then Owned_const else Owned in
    let shape : Kava_types.shape option =
      match (fact.shape, init) with
      | Some declared, _ -> Some declared
      | None, Some (Text _ | Template _ | Unary { operator = Type_of; _ }) -> Some Text
      | None, Some (Number _) -> Some Number
      | None, Some made -> (
        match Global_conversions.number_argument made with Some _ -> Some Number | None -> None)
      | None, None -> None
    in
    Ownership_names.declared ~name ~slot ~mode ~shape flow

let added_parameters (definition : 'name Ast.function_shape) =
  match (Ast.parameter_bindings definition.parameters) with { name = "this"; position = { origin = Desugared; _ } } :: _ -> 1 | _ -> 0

let parameters_held (definition : 'name Ast.function_shape) (fact : Ownership_facts.parameters option) : Ownership_facts.parameters =
  let added = added_parameters definition in
  let names = Ast.parameter_names definition.parameters in
  match fact with
  | None -> { holds = Long_lists.map shared_hold names; shapes = [] }
  | Some fact ->
    let added_names = List.filteri (fun i _ -> i < added) names in
    { holds = Long_lists.append (Long_lists.map shared_hold added_names) fact.holds;
      shapes = (if fact.shapes = [] then [] else Long_lists.append (Long_lists.map (fun _ -> None) added_names) fact.shapes) }

let maker_parameters (definition : 'name Ast.function_shape) walk : Ownership_facts.parameters option =
  match (definition.form, (Ast.parameter_binding definition.parameters), definition.statements) with
  | Makes_instances, Plain, [ _; Expression (Call { callee = Name (_, slot, _); _ }); _ ] -> (
    match Option.bind (Ownership_names.variable slot) (callee walk) with
    | Some (found : callee) ->
      let past_this list = match list with [] -> [] | _ :: rest -> rest in
      Some { holds = past_this found.holds; shapes = past_this found.shapes }
    | None -> None)
  | _ -> None

let parameters_known (definition : 'name Ast.function_shape) walk : Ownership_facts.parameters option =
  match maker_parameters definition walk with Some held -> Some held | None -> Ownership_facts.parameters_at (facts walk) definition.position

let callee_known ~name ~slot ~(definition : 'name Ast.function_shape) (flow : flow) =
  let held = parameters_held definition (parameters_known definition flow.walk) in
  let result = Ownership_facts.result_at (facts flow.walk) definition.position in
  (match Ownership_names.variable slot with
   | Some binding ->
     let signed = Ownership_facts.signed_shapes_at (facts flow.walk) definition.position in
     add_callee flow.walk binding { name; holds = held.holds; shapes = held.shapes; result; signed }
   | None -> ());
  flow

let hoisted_flow statements flow =
  List.fold_left
    (fun flow (statement : Ast.statement) ->
      match statement with
      | Declare (_, declarators) ->
        let count = List.length declarators in
        List.fold_left
          (fun flow (declarator : Ast.declarator) ->
            match declarator.pattern with
            | Leaf (To_name (name, slot, at)) -> (
              let flow = owned_declared ~name ~slot ~at ~count ~init:declarator.init flow in
              match declarator.init with Some (Function definition) -> callee_known ~name ~slot ~definition flow | _ -> flow)
            | _ -> flow)
          flow declarators
      | Function_declaration { definition; slot } -> callee_known ~name:definition.name ~slot ~definition flow
      | _ -> flow)
    flow statements

let numbered_binding (definition : 'name Ast.function_shape) number =
  let bound (slot : Ast.slot) = match slot with Local { hops = 0; binding; _ } -> Some binding | Local _ | Global _ | Undeclared | Unresolved -> None in
  match List.nth_opt definition.parameters.each number with
  | Some (Named_parameter { slot; _ }) -> bound slot
  | Some (Destructured_parameter _) -> None
  | None -> (
    match definition.parameters.rest with
    | Some (Named_rest { slot; _ }) when number = List.length definition.parameters.each -> bound slot
    | Some (Named_rest _ | Destructured_rest _) | None -> None)

let parameters_tracked (definition : 'name Ast.function_shape) (fact : Ownership_facts.parameters option) lent_items (flow : flow) : flow =
  let { holds; shapes } : Ownership_facts.parameters = parameters_held definition fact in
  if shapes <> [] && List.compare_lengths shapes holds <> 0 then
    invalid_arg "Ownership_scopes.parameters_tracked: a function's typed parameters and its holds are one list each, of its parameters";
  let owner : owner = In_function definition.number in
  let _, _, path =
    List.fold_left
      (fun (number, shapes_left, path) (held : Ownership_facts.parameter_hold) ->
        let declared, shapes_left = match shapes_left with shape :: rest -> (shape, rest) | [] -> (None, []) in
        let mode, shape =
          match (held.hold, (lent_items : Ownership_holds.visiting option)) with
          | Shared, Some visited when List.mem number visited.numbers -> (Part visited.container, visited.shape)
          | Shared, _ -> (Plain, declared)
          | Owned, _ -> (Owned, declared)
          | Lent, _ -> (Lent_parameter, declared)
          | In_out, _ -> (In_out, declared)
        in
        let path =
          match (mode, numbered_binding definition number) with
          | Plain, _ | _, None -> path
          | _, Some binding ->
            let tracked = { binding; name = held.name; mode; status = Live; owner; shape } in
            add_held flow.walk tracked;
            with_tracked path tracked
        in
        (number + 1, shapes_left, path))
      (0, shapes, flow.path) holds
  in
  { flow with path }

let rec items_declared (code : Ast.pattern) ~container ~shape (flow : flow) : flow =
  match code with
  | Leaf (To_name (name, slot, _)) ->
    if Ownership_holds.is_value shape then flow else Ownership_names.declared ~name ~slot ~mode:(Part container) ~shape flow
  | Leaf _ -> flow
  | Array_pattern (items, rest) ->
    let inner_shape number =
      match shape with
      | Some (Map_of (key, value)) -> (match number with 0 -> Some key | 1 -> Some value | _ -> None)
      | _ -> Ownership_holds.reached_shape shape Item
    in
    let _, flow =
      List.fold_left
        (fun (number, flow) (item : Ast.array_item) ->
          match item with
          | Item { pattern; _ } -> (number + 1, items_declared pattern ~container ~shape:(inner_shape number) flow)
          | Hole -> (number + 1, flow))
        (0, flow) items
    in
    (match rest with Some inner -> items_declared inner ~container ~shape:None flow | None -> flow)
  | Object_pattern (properties, rest) ->
    let flow =
      List.fold_left
        (fun flow (property : Ast.property_pattern) ->
          items_declared property.value.pattern ~container ~shape:(Ownership_holds.reached_shape shape (Field property.key)) flow)
        flow properties
    in
    (match rest with Some inner -> items_declared inner ~container ~shape:None flow | None -> flow)
