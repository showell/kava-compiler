open Reader_facts

let refused (reader : Reader_facts.t) rule index why : ('a, Refusal.t) result =
  Error { Refusal.rule; why; position = (Tokens.get reader.tokens index).position }

let enforced_only (reader : Reader_facts.t) rule =
  let first =
    List.fold_left
      (fun first (draft : draft) -> match first with Some (kept : draft) when (kept.index :> int) <= (draft.index :> int) -> first | _ -> Some draft)
      None reader.drafted
  in
  match first with
  | None -> Ok ()
  | Some draft -> refused reader rule draft.index (Reader_facts.drafted_text draft.addition ^ " isn't enforced yet, so a program can't use it")

type root_use = Length | Value | Subtracted

let measured_roots (terms : Claim_sizes.term list) =
  let measure_use (measure : Claim_sizes.measure) = match measure with Value -> Value | Length -> Length in
  List.rev
    (List.fold_left
       (fun roots (term : Claim_sizes.term) ->
         match term with
         | Plain atom -> (atom.root, measure_use atom.measure) :: roots
         | Difference { larger; smaller } -> (smaller, Subtracted) :: (larger.root, measure_use larger.measure) :: roots)
       [] terms)

let shape_fault (shape : Kava_types.shape) ~written ~root use =
  let is_number : bool = match shape with Number | Whole _ -> true | _ -> false in
  let is_lengthed : bool = match shape with Array_of _ | Text -> true | _ -> false in
  let measures = "a claim measures an array's or a string's length, or a number" in
  match use with
  | Length when is_lengthed -> ""
  | Length when is_number ->
    Printf.sprintf "the claim measures `%s.length`, but `%s` is %s, a number, which has no length: claim the number itself, `%s`" root root written root
  | Length -> Printf.sprintf "the claim measures `%s.length`, but `%s` is %s, whose `length` is no size: %s" root root written measures
  | (Value | Subtracted) when is_number -> ""
  | Value when is_lengthed ->
    Printf.sprintf "the claim measures `%s`, but `%s` is %s, which a size would read as a number made from its items: claim its length, `%s.length`" root root
      written root
  | Value -> Printf.sprintf "the claim measures `%s`, but `%s` is %s, which is no size: %s" root root written measures
  | Subtracted ->
    Printf.sprintf
      "the claim subtracts `%s`, but `%s` is %s: a difference's smaller side is a number its `requires` bounds: take it as a number parameter, `%s: i64`" root
      root written root

let destructured_names (reader : Reader_facts.t) (costed : costed) =
  let names = Hashtbl.create 16 in
  List.iter
    (fun (parameter : Reader_facts.parameter) ->
      match parameter.name with
      | Named _ -> ()
      | Patterned ->
        let past = (Tokens.past_closing reader.tokens parameter.index :> int) in
        let at = ref parameter.index in
        while (!at :> int) < past do
          (match (Tokens.get reader.tokens !at).kind with Name name -> Hashtbl.replace names name () | _ -> ());
          at := Tokens.next !at
        done)
    costed.parameters;
  names

let root_fault ~is_result_said ~named ~(by_name : (string, Reader_facts.parameter_type) Hashtbl.t) ~(destructured : unit -> (string, unit) Hashtbl.t) ~root use =
  let example = match use with Length -> Printf.sprintf "`%s: T[]` for an array of T, or `%s: string`" root root | Value | Subtracted -> Printf.sprintf "`%s: i64`" root in
  let said = if is_result_said then "" else Printf.sprintf "; give %s its result's type too" named in
  match Hashtbl.find_opt by_name root with
  | None when Hashtbl.mem (destructured ()) root ->
    Printf.sprintf
      "the claim's size names `%s`, a field of a destructured parameter of %s: a claim's size comes from its function's typed parameters alone: take `%s` as a parameter of its own, %s, and claim it there%s"
      root named root example said
  | None ->
    Printf.sprintf
      "the claim's size names `%s`, which is no parameter of %s: a claim's size comes from its function's typed parameters alone: pass `%s` as a typed parameter, %s, and claim it there%s"
      root named root example said
  | Some Untyped ->
    Printf.sprintf "the claim's size names `%s`, a parameter of %s with no type, and a claim measures typed parameters alone: type it by what it holds, %s%s" root named example said
  | Some (Typed { shape; written }) -> shape_fault shape ~written ~root use

let size_fault ~is_result_said ~named ~by_name ~destructured terms =
  let faults = List.filter_map (fun (root, use) -> match root_fault ~is_result_said ~named ~by_name ~destructured ~root use with "" -> None | fault -> Some fault) (measured_roots terms) in
  match faults with fault :: _ -> Some ("cost: " ^ fault) | [] -> None

let unusable = "isn't enforced yet, so a program can't use it"

let unmeasured named = Printf.sprintf "a `cost` claim on %s, which has no `size` generator, %s" named unusable

let read_fault (reader : Reader_facts.t) sized (costed : costed) =
  let name = match costed.function_name with Some "" | None -> None | Some name -> Some name in
  let given_name = match costed.binding_name with Some "" | None -> None | Some bound -> Some bound in
  let named =
    match (name, given_name) with
    | Some name, _ -> "`" ^ name ^ "`"
    | None, Some bound -> "the function expression given to `" ^ bound ^ "`"
    | None, None -> "a function with no name"
  in
  let unbuilt = match costed.kind with Function -> None | Method -> Some "a method" | Arrow -> Some "an arrow function" in
  match (unbuilt, name, given_name) with
  | Some unbuilt, _, _ -> Some (Printf.sprintf "a `cost` claim on %s %s" unbuilt unusable)
  | None, None, Some bound -> Some (Printf.sprintf "a `cost` claim on %s %s: declare it, `function %s(...)`" named unusable bound)
  | None, None, None -> Some (unmeasured named)
  | None, Some name, _ when not (Hashtbl.mem sized name) -> Some (unmeasured named)
  | None, Some _, _ -> (
    match costed.claim.over with
    | Constant -> None
    | Over { size; _ } ->
      let by_name = Hashtbl.create 16 in
      List.iter
        (fun (parameter : Reader_facts.parameter) ->
          match parameter.name with Named name when not (Hashtbl.mem by_name name) -> Hashtbl.add by_name name parameter.shape | Named _ | Patterned -> ())
        costed.parameters;
      let gathered = ref None in
      let destructured () = match !gathered with Some names -> names | None -> let names = destructured_names reader costed in gathered := Some names; names in
      size_fault ~is_result_said:costed.is_result_said ~named ~by_name ~destructured size.terms)

let rec pattern_fields (pattern : Ast.pattern) found =
  let rest_fields rest found = Option.fold ~none:found ~some:(fun rest -> pattern_fields rest found) rest in
  match pattern with
  | Leaf (To_name (name, _, _)) -> name :: found
  | Leaf (To_member _ | To_index _) -> found
  | Array_pattern (items, rest) ->
    List.fold_left (fun found (item : Ast.array_item) -> match item with Item item -> pattern_fields item.pattern found | Hole -> found) (rest_fields rest found) items
  | Object_pattern (properties, rest) ->
    List.fold_left (fun found (property : Ast.property_pattern) -> pattern_fields property.value.pattern (property.key :: found)) (rest_fields rest found) properties

let declared_parameters types (parameters : Ast.parameters) =
  let by_name = Hashtbl.create 16 and destructured = Hashtbl.create 16 in
  let typed (written : Written_type.t option) : Reader_facts.parameter_type =
    match written with None -> Untyped | Some written -> Typed { shape = Tree_types.written_shape types written; written = Written_type.spelling written }
  in
  let named name written = if not (Hashtbl.mem by_name name) then Hashtbl.add by_name name (typed written) in
  let patterned pattern = List.iter (fun name -> Hashtbl.replace destructured name ()) (pattern_fields pattern []) in
  List.iter
    (fun (parameter : Ast.parameter) -> match parameter with Named_parameter { name; written; _ } -> named name written | Destructured_parameter { pattern; _ } -> patterned pattern)
    parameters.each;
  Option.iter (fun (rest : Ast.rest) -> match rest with Named_rest { name; written; _ } -> named name written | Destructured_rest { pattern; _ } -> patterned pattern) parameters.rest;
  (by_name, destructured)

let declared_fault types sized (definition : Ast.declared_function) (claim : Ast.claim) =
  let named = "`" ^ definition.name ^ "`" in
  if not (Hashtbl.mem sized definition.name) then Some (unmeasured named)
  else
    match claim.over with
    | Constant -> None
    | Over { size; _ } ->
      let terms =
        match Claim_sizes.terms_of_expression size with
        | Some terms -> terms
        | None -> invalid_arg (Printf.sprintf "Rules_on_reader: at byte %d, a claim's size the reader read and the tree's reading refuses" claim.position.offset)
      in
      let by_name, destructured = declared_parameters types definition.parameters in
      size_fault ~is_result_said:(definition.result <> Unsaid) ~named ~by_name ~destructured:(fun () -> destructured) terms

let declared_claims (tree : Resolve.resolved_program) =
  let found = ref [] in
  Tree_nodes.iter
    (fun node -> match node with Tree_nodes.A_statement (Function_declaration { definition = { cost = Some claim; _ } as definition; _ }) -> found := (definition, claim) :: !found | _ -> ())
    (Ast.as_block tree.tree).statements;
  !found

let claims_measured (reader : Reader_facts.t) types (tree : Resolve.resolved_program) =
  let drafted_first =
    List.fold_left
      (fun least (draft : draft) -> let offset = Tokens.start_offset reader.tokens draft.index in match least with Some first when first <= offset -> least | _ -> Some offset)
      None reader.drafted
  in
  let sized = Hashtbl.create 16 in
  List.iter (fun name -> Hashtbl.replace sized name ()) reader.sized_functions;
  let read =
    Long_lists.map
      (fun (costed : costed) -> (Tokens.start_offset reader.tokens costed.claim.cost_word, (Tokens.get reader.tokens costed.claim.cost_word).position, read_fault reader sized costed))
      reader.cost_claims
  in
  let declared = Long_lists.map (fun (definition, (claim : Ast.claim)) -> (claim.position.offset, claim.position, declared_fault types sized definition claim)) (declared_claims tree) in
  let claims = List.stable_sort (fun (a, _, _) (b, _, _) -> compare a b) (Long_lists.append read declared) in
  match List.find_map (fun (offset, position, fault) -> Option.map (fun why -> (offset, position, why)) fault) claims with
  | None -> Ok ()
  | Some (offset, _, _) when (match drafted_first with Some first -> first < offset | None -> false) -> enforced_only reader Claims
  | Some (_, position, why) -> Error { Refusal.rule = Claims; why; position }

let ghosts_kept_apart (reader : Reader_facts.t) =
  let set listed = let table = Hashtbl.create 16 in List.iter (fun name -> Hashtbl.replace table name ()) listed; table in
  let ghost_names = set reader.ghost_names in
  let broken (met : use) =
    let is_ghost : bool = Hashtbl.mem ghost_names met.name in
    let named = "`" ^ met.name ^ "`" in
    match (met.code, met.role) with
    | Ordinary, Bound when is_ghost -> Some (named ^ " is a ghost's name, and ordinary code may not declare it")
    | Ordinary, (Bound | Field | Field_written) -> None
    | Ordinary, _ when is_ghost -> Some ("ordinary code may not read or write the ghost " ^ named)
    | Ghostly, (Assigned | Updated) when not is_ghost -> Some ("a ghost may not write " ^ named ^ ", which is no ghost")
    | Ghostly, Field_written -> Some ("a ghost may not write the field " ^ named ^ ": a ghost writes only a ghost variable, whole")
    | _ -> None
  in
  let rec uses (listed : use list) = match listed with [] -> Ok () | met :: rest -> ( match broken met with Some why -> refused reader Ghosts met.index why | None -> uses rest) in
  uses reader.uses
