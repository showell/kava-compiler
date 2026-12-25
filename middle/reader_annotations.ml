module S = Reader_state

let class_type_argument_refusal made =
  "a type argument on `new` is read for `Map`, `Set` and `Array`; an instance of `" ^ made ^ "` has its class's type, so write `new " ^ made ^ "(...)`"

let annotated st ~is_proved ~delete : Reader_facts.typed =
  let at = S.at st in
  let read = match Written_shapes.shape_at (S.tokens st) (Tokens.next at) with Ok read -> read | Error fault -> S.refuse_at st fault.at fault.why in
  let shape = Type_aliases.resolved (S.aliases st) read.shape in
  let written = S.one_line st { first = Tokens.next at; past = read.next } in
  delete st { Reader_facts.first = at; past = read.next };
  let is_fact : bool = is_proved && S.code st = Ordinary in
  if not is_fact then
    S.record st (fun b -> { b with drafted = { addition = Type_annotation { written }; index = at } :: b.drafted });
  S.set_place st read.next;
  ({ shape; written } : Reader_facts.typed)

let annotation st ~is_proved = annotated st ~is_proved ~delete:S.delete_type

let member_annotation st ~is_proved = annotated st ~is_proved ~delete:S.delete_stretch

let made_type st ~made =
  let at = S.at st in
  let tokens = S.tokens st in
  let shape_read =
    match made with
    | "Map" | "Set" ->
      let read = match Written_shapes.shape_at tokens at with Ok read -> read | Error fault -> S.refuse_at st fault.at fault.why in
      (match read.shape with Map_of _ | Set_of _ -> () | _ -> S.refuse_at st read.next ("expected `(` after `new " ^ made ^ "`'s type argument"));
      Some read
    | _ -> None
  in
  match shape_read with
  | Some read ->
    let shape = Type_aliases.resolved (S.aliases st) read.shape in
    let written = S.one_line st { first = at; past = read.next } in
    S.delete_type st { first = Tokens.next at; past = read.next };
    if S.code st = Ordinary then
      S.record st (fun b -> { b with typed_makes = { made_offset = Tokens.start_offset (S.tokens st) at; shape; written } :: b.typed_makes })
    else S.record st (fun b -> { b with drafted = { addition = Type_annotation { written }; index = at } :: b.drafted });
    S.set_place st read.next
  | None ->
    S.advance st;
    S.refuse st (class_type_argument_refusal made)

let is_typed (parameter : Reader_facts.parameter) : bool = match parameter.shape with Typed _ -> true | Untyped -> false

let add_signature st ~site ~(parameters : Reader_facts.parameter list) ~(result : Reader_facts.result_type) =
  let has_result : bool = match result with Typed_result _ | Void_result -> true | Untyped_result -> false in
  if has_result || List.exists is_typed parameters then begin
    let tokens = S.tokens st in
    let signed (parameter : Reader_facts.parameter) = { Reader_facts.name = parameter.name; shape = parameter.shape; is_rest = parameter.rest } in
    let signature =
      {
        Reader_facts.function_offset = Tokens.start_offset tokens site;
        parameters = Long_lists.map signed parameters;
        result;
      }
    in
    let typed_parameters =
      List.fold_left
        (fun newest_first (parameter : Reader_facts.parameter) ->
          match (parameter.name, parameter.shape) with
          | Named _, Typed typed -> { Reader_facts.name_offset = Tokens.start_offset tokens parameter.index; shape = typed.shape } :: newest_first
          | _ -> newest_first)
        (S.building st).typed_parameters parameters
    in
    S.record st (fun b -> { b with signatures = signature :: b.signatures; typed_parameters })
  end

let result_type st : Reader_facts.result_type =
  if S.is_punct st ":" && (S.next_token st).kind = Name "void" then begin
    let past = Tokens.plus (S.at st) 2 in
    S.delete_type st { first = S.at st; past };
    S.set_place st past;
    Void_result
  end
  else if S.is_punct st ":" then Typed_result (annotation st ~is_proved:true)
  else Untyped_result

let body_returns_closure st : bool =
  if not (S.is_punct st "{") then false
  else begin
    let tokens = S.tokens st in
    let kind_at index = (Tokens.get tokens index).kind in
    let past = Tokens.past_closing tokens (S.at st) in
    let is_function_inside first stop : bool =
      let rec scan at = at < stop && (match (kind_at at, kind_at (Tokens.next at)) with
          | Lexer.Punct "=>", _ | Name "function", _ | Punct ")", Punct "{" -> true
          | _ -> scan (Tokens.next at)) in
      scan first
    in
    let is_arrow_ahead first : bool =
      let rec scan at = match kind_at at with Punct "=>" -> true | Punct (";" | "{" | "}") | End -> false | _ -> scan (Tokens.next at) in
      scan first
    in
    let rec scan at depth =
      if at >= past then false
      else
        let kind = kind_at at in
        let depth = match kind with Punct "{" -> depth + 1 | Punct "}" -> max 0 (depth - 1) | _ -> depth in
        let is_closure_returned : bool =
          depth = 1 && kind = Name "return"
          &&
          let after = Tokens.next at in
          match kind_at after with
          | Name "function" -> true
          | Name _ -> kind_at (Tokens.next after) = Punct "=>"
          | Punct "(" -> is_arrow_ahead (Tokens.past_closing tokens after)
          | Punct "{" -> is_function_inside (Tokens.next after) (Tokens.past_closing tokens after)
          | _ -> false
        in
        is_closure_returned || scan (Tokens.next at) depth
    in
    scan (Tokens.next (S.at st)) 1
  end

let check_result_said st ~site ~name ~parameters ~(result : Reader_facts.result_type) ~is_constructor =
  let is_unsaid : bool = match result with Untyped_result -> true | _ -> false in
  if is_unsaid && (not is_constructor) && List.exists is_typed parameters then begin
    let named =
      match (name, (S.token_at st site).kind) with
      | Some written, _ -> "`" ^ written ^ "`"
      | None, Name word when word <> "function" -> "`" ^ word ^ "`"
      | None, _ -> "the function"
    in
    let unsaid = "type: " ^ named ^ " has typed parameters and no result type" in
    let why =
      if body_returns_closure st then
        String.concat " "
          [ unsaid ^ ": it returns a closure, a function value,"; "and Kava has no function type yet: keep the closure's state";
            "in a record and pass it to named functions, as"; "`type State = { n: i32 }` with `function step(inout state: State): i32`" ]
      else unsaid ^ ": if it returns nothing, say so with `: void`; else give its result's type"
    in
    S.refuse_at st site why
  end
