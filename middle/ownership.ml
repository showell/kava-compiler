(* KavaScript's ownership rules: ownership.mli says what each entry is.
   Roc oracle: KavaOwnership. *)

type expects = Expects_as_code | Expects_cut

(* The refusal of a program whose text without its additions the subset's
   parser refuses. *)
let subset_refusal = "the program without its additions is not in the JavaScript subset"

let blanked_text (reader : Reader_facts.t) expects =
  let expect_cuts =
    match expects with
    | Expects_as_code ->
      Long_lists.map
        (fun (expected : Reader_facts.expected) ->
          Edits.deletion reader.text
            { start = Tokens.start_offset reader.tokens expected.keyword; stop = Tokens.end_offset reader.tokens expected.keyword }
            Spaces_after)
        reader.expects
    | Expects_cut ->
      Long_lists.map (fun expected -> Edits.deletion reader.text (Reader_facts.expect_span reader expected) Spaces_after) reader.expects
  in
  Edits.blanked reader.text (Long_lists.append reader.strip_cuts (Long_lists.append (Reader_facts.tree_cut_spans reader) expect_cuts))

let parse_blanked reader expects =
  match Front_end.resolved_program (blanked_text reader expects) Ast.Core with
  | Ok resolved -> Ok resolved
  | Error (fault : Lexer.fault) -> Error { Refusal.rule = Parse; why = subset_refusal ^ ": " ^ fault.why; position = fault.position }

(* Each variable's declared type (Ownership_facts.declared_type_at), or an
   array literal's of number or string literals alone, noted for A4. *)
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
  let note binding (at : Lexer.source_position) (init : Ast.expression option) =
    let shape =
      match (Ownership_facts.declared_type_at facts at.offset, init) with
      | Some shape, _ -> Some shape
      | None, Some (Array_lit (items, _)) -> literal_items items
      | None, Some (New (Name ("Map", Global _, _), [ Single (Array_lit (entries, _)) ], _)) -> (
        (* A Map written with literal entries of scalars: its keys' and
           values' types are the literals'. *)
        let pair (entry : Ast.element) : (Kava_types.shape * Kava_types.shape) option =
          let scalar (code : Ast.expression) : Kava_types.shape option = match code with Number _ -> Some Number | Text _ -> Some Text | _ -> None in
          match entry with
          | Single (Array_lit ([ Single key; Single value ], _)) -> (
            match (scalar key, scalar value) with Some key, Some value -> Some (key, value) | _ -> None)
          | _ -> None
        in
        match Long_lists.map pair entries with
        | Some first :: rest when List.for_all (fun each -> each = Some first) rest -> Some (Map_of (fst first, snd first))
        | _ -> None)
      | None, _ -> None
    in
    (match (shape, init) with
     | None, Some (New (Name ("Map", Global _, _), _, _)) -> Ownership_paths.add_untyped_map walk binding
     | _ -> ());
    if Ownership_facts.declared_type_at facts at.offset <> None then Ownership_paths.add_declared_typed walk binding;
    match shape with Some shape -> Ownership_paths.add_declared_shape walk binding shape | None -> ()
  in
  let parameters : 'name. 'name Ast.function_shape -> unit =
   fun definition ->
    match definition.parameters.binding with
    | Plain -> List.iteri (fun number (named : Ast.parameter_name) -> note (Binding.nth definition.base number) named.position None) definition.parameters.names
    | Patterned _ -> ()
  in
  Tree_nodes.iter
    (fun node ->
      match node with
      | A_statement (Declare (_, declarators)) ->
        List.iter
          (fun (declarator : Ast.declarator) ->
            match declarator.pattern with
            | Leaf (To_name (_, slot, at)) -> ( match Ownership_names.variable slot with Some binding -> note binding at declarator.init | None -> ())
            | _ -> ())
          declarators
      | An_expression (Function definition) -> parameters definition
      | A_statement (Function_declaration { definition; _ }) -> parameters definition
      | _ -> ())
    resolved.tree.statements

(* The method names of the builtins (Ownership_fresh.builtin_methods), for
   Ownership_global_loans: a call of one reaches no program function. *)
let builtin_method_names =
  let names = Hashtbl.create 128 in
  List.iter (fun name -> Hashtbl.replace names name ()) Ownership_fresh.builtin_methods;
  names

let is_builtin_method name : bool = Hashtbl.mem builtin_method_names name

let found_with_spends (reader : Reader_facts.t) (resolved : Resolve.resolved_program) ~(uses : Global_uses.t) =
  let facts = Ownership_facts.facts reader in
  let classes =
    Ownership_classes.of_program resolved reader
      ~is_owned_result:(fun position -> (Ownership_facts.result_at facts position).is_owned)
      ~is_changing_builtin:Ownership_holds.is_changing_method
  in
  let argument_hold offset = Ownership_facts.argument_hold_at facts offset in
  let global_loans =
    Ownership_global_loans.made ~statements:resolved.tree.statements ~uses
      ~is_owned_at:(fun offset -> Ownership_facts.owned_at facts offset <> None)
      ~is_changing:(fun name -> Ownership_holds.is_changing_method name || Ownership_classes.is_changing_method classes name) ~is_builtin_method ~argument_hold
  in
  let walk = Ownership_paths.started facts ~classes ~loan_hooks:(Ownership_global_loans.hooks global_loans) ~binding_count:resolved.binding_count in
  declared_shapes_noted resolved walk;
  (* Q8 leaves the program's own top-level declarations alone: made once,
     they live as long as the program. *)
  List.iter
    (fun (statement : Ast.statement) ->
      match statement with
      | Declare (_, declarators) ->
        List.iter
          (fun (declarator : Ast.declarator) ->
            match declarator.pattern with Leaf (To_name (_, _, at)) -> Ownership_paths.add_made_once walk at | _ -> ())
          declarators
      | _ -> ())
    resolved.tree.statements;
  try
    let _out : Ownership_paths.out = Ownership_walk.block resolved.tree { path = Ownership_paths.empty_path; walk } in
    match List.find_opt (fun offset -> not (Ownership_paths.is_matched walk offset)) (Ownership_facts.parameter_offsets facts) with
    | Some offset ->
      (* The reader read a function's holds where the parse finds no
         function: kava's bug, not the program's (C4). *)
      invalid_arg (Printf.sprintf "Ownership.found: the parameters' holds at byte %d match no function, a fault of kava's own" offset)
    | None -> (
      match
        Ownership_global_loans.refusal global_loans ~is_builtin_method ~argument_hold ~handovers:(Ownership_paths.found walk).handovers
          resolved.tree.statements
      with
      | Some refusal -> Error refusal
      | None ->
      match Ownership_paths.plain_bound walk with
      | Some (at, why) -> Error { Refusal.rule = Ownership; why; position = at }
      | None -> Ok (Ownership_paths.found walk, Ownership_paths.owned_spends walk))
  with Ownership_names.Refused refusal -> Error refusal

let found reader resolved ~uses = Result.map fst (found_with_spends reader resolved ~uses)
