let subset_refusal = "the program without its additions is not in the JavaScript subset"

let blanked_text (reader : Reader_facts.t) = Edits.blanked reader.text (Reader_facts.parser_spans reader)

let vm_text (reader : Reader_facts.t) = Edits.blanked reader.text (Reader_facts.vm_spans reader)

let parsed_blanked reader =
  match Front_end.resolved_program (blanked_text reader) Ast.Core with
  | Ok resolved -> Ok resolved
  | Error (fault : Lexer.fault) -> Error { Refusal.rule = Parse; why = subset_refusal ^ ": " ^ fault.why; position = fault.position }

let parse_blanked reader = Result.bind (parsed_blanked reader) One_effect.kava_tree

let declared_shapes_noted (resolved : Resolve.resolved_program) walk =
  let facts = Ownership_paths.facts walk in
  let literal_items (items : Ast.element list) : Kava_types.shape option =
    let is_number (item : Ast.element) : bool = match item with Single (Number _) -> true | _ -> false in
    let is_text (item : Ast.element) : bool = match item with Single (Text _) -> true | _ -> false in
    if items = [] then None
    else if List.for_all is_number items then Some (Array_of Number)
    else if List.for_all is_text items then Some (Array_of Text)
    else None
  in
  let note binding (at : Source_position.t) (init : Ast.expression option) =
    let shape =
      match (Ownership_facts.declared_type_at facts at.offset, init) with
      | Some shape, _ -> Some shape
      | None, Some (Array_lit (items, _)) -> literal_items items
      | None, _ -> None
    in
    if Ownership_facts.declared_type_at facts at.offset <> None then Ownership_paths.add_declared_typed walk binding;
    match shape with Some shape -> Ownership_paths.add_declared_shape walk binding shape | None -> ()
  in
  let parameters : 'name. 'name Ast.function_shape -> unit =
   fun definition ->
    match Ast.parameter_binding definition.parameters with
    | Plain -> List.iteri (fun number (named : Ast.parameter_name) -> note (Binding.nth definition.base number) named.position None) (Ast.parameter_bindings definition.parameters)
    | Patterned _ -> ()
  in
  Tree_nodes.iter
    (fun node ->
      match node with
      | A_statement ((Declare _ | Declare_owned _) as declaring) -> let declarators = Ast.declarators declaring in
        List.iter
          (fun (declarator : Ast.declarator) ->
            match declarator.pattern with
            | Leaf (To_name (_, slot, at)) -> ( match Ownership_names.variable slot with Some binding -> note binding at (Option.map Ast.value_expression declarator.init) | None -> ())
            | _ -> ())
          declarators
      | An_expression (Function definition) -> parameters definition
      | A_statement (Function_declaration { definition; _ }) -> parameters definition
      | _ -> ())
    (Ast.program_statements resolved.tree)

let builtin_method_names =
  let names = Hashtbl.create 128 in
  List.iter (fun name -> Hashtbl.replace names name ()) Ownership_fresh.builtin_methods;
  names

let is_builtin_method name : bool = Hashtbl.mem builtin_method_names name

let found_with_spends (reader : Reader_facts.t) (types : Tree_types.t) (resolved : Resolve.resolved_program) ~(uses : Global_uses.t) =
  let facts = Ownership_facts.facts reader types in
  let literal_methods = Ownership_fresh.literal_methods (Ast.as_block resolved.tree) in
  let argument_hold offset = Ownership_facts.argument_hold_at facts offset in
  let global_loans =
    Ownership_global_loans.made ~statements:(Ast.program_statements resolved.tree) ~uses
      ~is_owned_at:(fun offset -> Ownership_facts.owned_at facts offset <> None)
      ~is_builtin_method ~argument_hold
  in
  let walk = Ownership_paths.started facts ~literal_methods ~loan_hooks:(Ownership_global_loans.hooks global_loans) ~binding_count:resolved.binding_count in
  declared_shapes_noted resolved walk;
  List.iter
    (fun (statement : Ast.statement) ->
      match statement with
      | (Declare _ | Declare_owned _) as declaring ->
        let declarators = Ast.declarators declaring in
        List.iter
          (fun (declarator : Ast.declarator) ->
            match declarator.pattern with Leaf (To_name (_, _, at)) -> Ownership_paths.add_made_once walk at | _ -> ())
          declarators
      | _ -> ())
    (Ast.program_statements resolved.tree);
  try
    let _out : Ownership_paths.out = Ownership_walk.block (Ast.as_block resolved.tree) { path = Ownership_paths.empty_path; walk } in
    match List.find_opt (fun offset -> not (Ownership_paths.is_matched walk offset)) (Ownership_facts.parameter_offsets facts) with
    | Some offset ->
      invalid_arg (Printf.sprintf "Ownership.found: the parameters' holds at byte %d match no function, a fault of kava's own" offset)
    | None -> (
      match
        Ownership_global_loans.refusal global_loans ~is_builtin_method ~argument_hold ~handovers:(Ownership_paths.found walk).handovers
          (Ast.program_statements resolved.tree)
      with
      | Some refusal -> Error refusal
      | None ->
      match Ownership_paths.plain_bound walk with
      | Some (at, why) -> Error { Refusal.rule = Ownership; why; position = at }
      | None -> Ok (Ownership_paths.found walk, Ownership_paths.owned_spends walk))
  with Ownership_names.Refused refusal -> Error refusal

let found reader types resolved ~uses = Result.map fst (found_with_spends reader types resolved ~uses)
