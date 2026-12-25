module S = Reader_state

type member = Plain_function | Class_constructor | Class_method

type placing = { member : member; kind : Reader_facts.function_kind; name : string option; site : Tokens.index }

type costing = {
  parameters : Reader_facts.parameter list;
  result : Reader_facts.result_type;
  kind : Reader_facts.function_kind;
  binding_name : string option;
  name : string option;
  claims : Reader_facts.claim list;
}

let binding_name st (placing : placing) =
  let kind_at index = (S.token_at st index).kind in
  let is_expression : bool = placing.kind = Function && placing.name = None && (placing.site :> int) >= 2 in
  let is_assigned : bool = kind_at placing.site = Lexer.Name "function" && kind_at (Tokens.previous placing.site) = Lexer.Punct "=" in
  if is_expression && is_assigned then match kind_at (Tokens.back placing.site 2) with Name word -> Some word | _ -> None else None

let add_holds st ~site (parameters : Reader_facts.parameter list) =
  if not (List.for_all (fun (parameter : Reader_facts.parameter) -> parameter.hold = Kava_types.Shared) parameters) then begin
    let holds = Long_lists.map (fun (parameter : Reader_facts.parameter) -> { Reader_facts.parameter = parameter.name; hold = parameter.hold }) parameters in
    let held = { Reader_facts.function_offset = Tokens.start_offset (S.tokens st) site; holds } in
    S.record st (fun b -> { b with parameter_holds = held :: b.parameter_holds })
  end

let add_contracted st ~site ~name (parameters : Reader_facts.parameter list) clauses =
  if clauses <> [] then begin
    let contracted =
      {
        Reader_facts.function_offset = Tokens.start_offset (S.tokens st) site;
        function_name = name;
        parameters = Long_lists.map (fun (parameter : Reader_facts.parameter) -> { Reader_facts.name = parameter.name; shape = parameter.shape }) parameters;
        clauses;
      }
    in
    S.record st (fun b -> { b with contracted_functions = contracted :: b.contracted_functions })
  end

let result_named = "`result` names the value an `ensures` checks: rename this variable"

let check_result_unnamed st =
  let is_named (met : Reader_facts.use) : bool =
    String.equal met.name "result" && met.code <> Clausal && met.role <> Field && met.role <> Field_written
  in
  match List.find_opt is_named (List.rev (S.building st).uses) with
  | Some met -> S.refuse_at st met.index result_named
  | None -> ()

let is_said (result : Reader_facts.result_type) : bool = match result with Untyped_result -> false | Typed_result _ | Void_result -> true

let costed_claims (costing : costing) body =
  Long_lists.map
    (fun claim ->
      {
        Reader_facts.function_name = costing.name;
        claim;
        body;
        kind = costing.kind;
        parameters = costing.parameters;
        is_result_said = is_said costing.result;
        binding_name = costing.binding_name;
      })
    costing.claims

let close_body st ~(stretch : Reader_facts.stretch) ~(result : Reader_facts.result_type) cost_claims =
  S.close_frame st;
  S.record st (fun b ->
      {
        b with
        bodies = stretch :: b.bodies;
        bodies_typed = { body = stretch; is_typed = is_said result } :: b.bodies_typed;
        cost_claims = List.rev_append cost_claims b.cost_claims;
      })

let close_block_body st (costing : costing) ~open_offset ~close_offset ~(stretch : Reader_facts.stretch) =
  close_body st ~stretch ~result:costing.result (costed_claims costing (Framed { open_offset; close_offset }));
  match costing.name with
  | None -> ()
  | Some name -> S.record st (fun b -> { b with declared_functions = { name; body = stretch } :: b.declared_functions })
