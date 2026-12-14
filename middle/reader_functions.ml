(* What a function's reading carries. Roc oracle: KavaReaderFunctions. *)

module S = Reader_state

type member = Plain_function | Class_constructor | Class_method

type placing = { member : member; kind : Reader_facts.function_kind; invariants : Check_texts.clause list; name : string option; site : Tokens.index }

type costing = {
  contract : Check_texts.contract;
  kind : Reader_facts.function_kind;
  binding_name : string option;
  name : string option;
  claims : Reader_facts.claim list;
  proves_result : bool;
}

let binding_name st (placing : placing) =
  let kind_at index = (S.token_at st index).kind in
  let is_expression : bool = placing.kind = Function && placing.name = None && (placing.site :> int) >= 2 in
  let is_assigned : bool = kind_at placing.site = Lexer.Name "function" && kind_at (Tokens.previous placing.site) = Lexer.Punct "=" in
  if is_expression && is_assigned then match kind_at (Tokens.back placing.site 2) with Name word -> Some word | _ -> None else None

let add_holds st ~site (parameters : Check_texts.parameter list) =
  if not (List.for_all (fun (parameter : Check_texts.parameter) -> parameter.hold = Kava_types.Shared) parameters) then begin
    let holds = Long_lists.map (fun (parameter : Check_texts.parameter) -> { Reader_facts.parameter = parameter.name; hold = parameter.hold }) parameters in
    let held = { Reader_facts.function_offset = Tokens.start_offset (S.tokens st) site; holds } in
    S.record st (fun b -> { b with parameter_holds = held :: b.parameter_holds })
  end

let code_with_olds st (stretch : Reader_facts.stretch) =
  let tokens = S.tokens st in
  let code = Buffer.create 32 in
  let rec each at last_end count olds_newest_first =
    if at >= stretch.past then begin
      S.set_olds_count st count;
      (Buffer.contents code, List.rev olds_newest_first)
    end
    else begin
      let here = S.token_at st at in
      let start = Tokens.start_offset tokens at in
      if start > last_end && at > stretch.first then Buffer.add_char code ' ';
      let is_called : bool = (S.token_at st (Tokens.next at)).kind = Punct "(" in
      let is_field : bool = (S.token_at st (Tokens.previous at)).kind = Punct "." in
      if here.kind = Name "old" && is_called && not is_field then begin
        let closing = Tokens.past_closing tokens (Tokens.next at) in
        let count = count + 1 in
        let local = "$kava_old_" ^ string_of_int count in
        let saved = { Check_texts.local; code = S.one_line st { first = Tokens.plus at 2; past = Tokens.previous closing } } in
        Buffer.add_string code local;
        each closing (Tokens.end_offset tokens (Tokens.previous closing)) count (saved :: olds_newest_first)
      end
      else begin
        Buffer.add_string code (S.one_line st { first = at; past = Tokens.next at });
        each (Tokens.next at) (Tokens.end_offset tokens at) count olds_newest_first
      end
    end
  in
  each stretch.first (Tokens.start_offset tokens stretch.first) (S.olds_count st) []

let add_contracted st ~site ~name (parameters : Check_texts.parameter list) clauses =
  if clauses <> [] then begin
    let contracted =
      {
        Reader_facts.function_offset = Tokens.start_offset (S.tokens st) site;
        function_name = name;
        parameters = Long_lists.map (fun (parameter : Check_texts.parameter) -> { Reader_facts.name = parameter.name; shape = parameter.shape }) parameters;
        clauses;
      }
    in
    S.record st (fun b -> { b with contracted_functions = contracted :: b.contracted_functions })
  end

let result_named = "`result` names the value an `ensures` or a result's type checks: rename this variable"

let check_result_kept_apart st ~results_mark (stretch : Reader_facts.stretch) =
  let is_result (met : Reader_facts.use) : bool =
    met.index >= stretch.first && met.index < stretch.past && met.code <> Clausal && met.role <> Field && met.role <> Field_written
  in
  match List.find_opt is_result (S.added_since (S.building st).results_named ~mark:results_mark) with
  | Some met -> S.refuse_at st met.index result_named
  | None -> ()

let costed_claims (costing : costing) body =
  let contract = costing.contract in
  let is_result_said : bool = match contract.result with Untyped_result -> false | Typed_result _ | Void -> true in
  Long_lists.map
    (fun claim ->
      { Reader_facts.function_name = costing.name; claim; body; kind = costing.kind; parameters = contract.parameters; is_result_said; binding_name = costing.binding_name })
    costing.claims

let close_body st ~(stretch : Reader_facts.stretch) (contract : Check_texts.contract) cost_claims =
  let returns = S.close_frame st in
  let is_typed : bool = match contract.result with Untyped_result -> false | Typed_result _ | Void -> true in
  S.record st (fun b ->
      {
        b with
        bodies = stretch :: b.bodies;
        bodies_typed = { body = stretch; is_typed } :: b.bodies_typed;
        cost_claims = List.rev_append cost_claims b.cost_claims;
      });
  returns

(* A checked body's ways out: each `return`'s value held as `result` and
   the [exits] checks run on it, and, when the body doesn't end in a
   `return`, the checks before its `}` at [close_offset]. *)
let exit_edits st (returns : S.return_site list) ~exits ~close_offset ~past =
  let tokens = S.tokens st in
  let each (site : S.return_site) =
    let value = match site.returned with Valued -> "" | Bare -> " undefined" in
    let held = Edits.replacement { start = Tokens.start_offset tokens site.keyword; stop = Tokens.end_offset tokens site.keyword } ("{ const result =" ^ value) in
    let checked =
      match site.ending with
      | Written_semicolon { end_offset } -> Edits.insertion end_offset (" " ^ exits ^ " return result; }")
      | Inserted_semicolon { end_offset } -> Edits.insertion end_offset ("; " ^ exits ^ " return result; }")
    in
    [ held; checked ]
  in
  let ends_in_return : bool = match List.rev returns with site :: _ -> site.next_token = past | [] -> false in
  let at_returns = Long_lists.concat_map each returns in
  if ends_in_return then at_returns else Long_lists.append at_returns [ Edits.insertion close_offset ("{ const result = undefined; " ^ exits ^ " } ") ]

let close_block_body st (costing : costing) ~open_offset ~close_offset ~(stretch : Reader_facts.stretch) ~results_mark =
  let contract = costing.contract in
  let claimed = costed_claims costing (Framed { open_offset; close_offset }) in
  let returns = close_body st ~stretch contract claimed in
  let entered_contract =
    match costing.name with
    | None -> contract
    | Some name ->
      S.record st (fun b -> { b with declared_functions = { name; body = stretch } :: b.declared_functions });
      (* A declared function's parameters are guarded at each call from
         untyped code, never at its entry. *)
      (match Check_texts.edge_guards contract with
       | [] -> ()
       | guards -> S.record st (fun b -> { b with edge_guards = { function_name = name; guards } :: b.edge_guards }));
      { contract with parameters = Long_lists.map (fun (parameter : Check_texts.parameter) -> { parameter with shape = Untyped }) contract.parameters }
  in
  let entry = Check_texts.entry_checks (S.file st) entered_contract in
  let exits = Check_texts.exit_checks (S.file st) contract in
  let entered = if entry = "" then [] else [ Edits.insertion open_offset (" " ^ entry) ] in
  if exits = "" then begin
    (* A proved `ensures` names `result` too. *)
    if costing.proves_result then check_result_kept_apart st ~results_mark stretch;
    S.add_edits st ~strip_cuts:[] ~checked_edits:entered
  end
  else begin
    check_result_kept_apart st ~results_mark stretch;
    S.add_edits st ~strip_cuts:[] ~checked_edits:(Long_lists.append entered (exit_edits st returns ~exits ~close_offset ~past:stretch.past))
  end
