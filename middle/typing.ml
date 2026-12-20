module State = Typing_state

type proved = { typing : Typing_facts.t; traps : Trap.t list }

let refusal why position : Refusal.t = { rule = Typing; why; position }

let reserved_name_refusal (reader : Reader_facts.t) =
  List.find_map
    (fun (met : Reader_facts.use) ->
      if met.role = Bound && List.mem met.name Typing_shapes.reserved_names then
        Some (refusal (Typing_texts.reserved_name_refusal met.name) (Tokens.get reader.tokens met.index).position)
      else None)
    reader.uses

let unjudged_power_refusal (reader : Reader_facts.t) =
  let rec first (index : Tokens.index) =
    if (index :> int) >= Tokens.count reader.tokens then None
    else
      let token = Tokens.get reader.tokens index in
      match token.kind with Punct ("**" | "**=") -> Some (refusal Typing_texts.unjudged_power_refusal token.position) | _ -> first (Tokens.next index)
  in
  first Tokens.first

let power_literals (reader : Reader_facts.t) =
  let found = Hashtbl.create 4 in
  let count = Tokens.count reader.tokens in
  let token_at index = Tokens.plus Tokens.first index in
  let kind_at index = (Tokens.get reader.tokens (token_at index)).kind in
  let literal_at index = match kind_at index with Lexer.Number _ -> Tokens.one_line reader.tokens reader.text ~first:(token_at index) ~past:(token_at (index + 1)) | _ -> "" in
  for index = 1 to count - 2 do
    let token = Tokens.get reader.tokens (token_at index) in
    if token.kind = Punct "**" then begin
      let is_opening at : bool = match kind_at at with Punct ("(" | "-") -> true | _ -> false in
      let right = ref (index + 1) in
      while !right + 1 < count && is_opening !right do incr right done;
      let left = ref (index - 1) in
      while !left > 0 && kind_at !left = Punct ")" do decr left done;
      Hashtbl.replace found token.position.offset (literal_at !left, literal_at !right)
    end
  done;
  found

let nothing_proved = { typing = Typing_facts.nothing_proved; traps = [] }

type flat = { faults : Refusal.t list; coercion_faults : Refusal.t list; traps : Trap.t list }

let flattened (state : State.t) =
  let faults = ref [] and coercion_faults = ref [] and traps = ref [] in
  let rec each findings_newest_first =
    List.iter
      (fun (finding : State.finding) ->
        match finding with
        | Fault fault -> faults := fault :: !faults
        | Coercion_fault fault -> coercion_faults := fault :: !coercion_faults
        | Trap_met trap -> traps := trap :: !traps
        | Body number -> each (match Hashtbl.find_opt state.bodies number with Some found -> found | None -> invalid_arg "Typing.flattened: a body met is walked")
        | Given variable -> (
          match Hashtbl.find_opt state.literal_given variable with
          | Some given -> faults := refusal (Typing_texts.literal_given_refusal given) given.at :: !faults
          | None -> ()))
      (List.rev findings_newest_first)
  in
  each state.findings;
  { faults = List.rev !faults; coercion_faults = List.rev !coercion_faults; traps = List.rev !traps }

let proved_tables (reader : Reader_facts.t) (state : State.t) flat =
  let module Places = Typing_facts.Position_map in
  let place offset = match Tokens.index_at_offset reader.tokens offset with Some index -> (Tokens.get reader.tokens index).position | None -> invalid_arg "Typing: no token at a typed parameter" in
  let bindings =
    List.fold_left
      (fun bindings (at, variable) ->
        match State.variable_binding state variable with
        | Typed shape | Local (Declared shape) -> Places.add at shape bindings
        | Local (Plain shape) when not (Typing_shapes.is_changeable shape) -> Places.add at shape bindings
        | _ -> bindings)
      Places.empty (List.rev state.declared)
  in
  let bindings = List.fold_left (fun bindings (parameter : Reader_facts.typed_parameter) -> Places.add (place parameter.name_offset) parameter.shape bindings) bindings reader.typed_parameters in
  let facts = Places.fold (fun at shape facts -> Typing_facts.binding_added facts at shape) bindings state.facts in
  let unknowns =
    List.fold_left
      (fun unknowns (at, variable) ->
        match State.variable_binding state variable with
        | Local (Unknown { why; _ }) when (at : Lexer.source_position).origin = Lexer.Written -> Places.add at why unknowns
        | _ -> unknowns)
      Places.empty (List.rev state.declared)
  in
  let facts = Places.fold (fun at why facts -> Typing_facts.unknown_binding_added facts at why) unknowns facts in
  let facts =
    match reader.typed_fields with field :: _ -> Typing_facts.declared_field_met facts (Tokens.get reader.tokens field.name_index).position | [] -> facts
  in
  let met = Hashtbl.create 16 in
  List.iter
    (fun (trap : Trap.t) ->
      let key = (trap.position.offset, trap.operation) in
      if Hashtbl.mem met key then invalid_arg (Printf.sprintf "Typing: the trap at byte %d is met twice" trap.position.offset);
      Hashtbl.replace met key ())
    flat.traps;
  { typing = facts; traps = flat.traps }

let is_widened (one : Kava_types.shape) (other : Kava_types.shape) : bool =
  Kava_types.equal one other || match Typing_shapes.meeting_type one other with Some met -> Kava_types.equal met other | None -> false

let settled_shape ~(writes : Kava_types.shape list) ~(reads : Kava_types.shape list) : Kava_types.shape option =
  let fits candidate = List.for_all (fun w -> is_widened w candidate) writes && List.for_all (fun r -> is_widened candidate r) reads in
  let numeric : Kava_types.shape list = [ Whole I32; Whole I64; Number ] in
  let candidates =
    match writes with [] when reads = [] -> [] | [] -> Long_lists.append reads numeric | first :: rest -> [ List.fold_left (fun wide w -> if is_widened wide w then w else wide) first rest ]
  in
  List.find_opt fits candidates

let walked (reader : Reader_facts.t) (resolved : Resolve.resolved_program) ~written_methods ~loans ~bare_items classes =
  let typed_names = Hashtbl.create 16 in
  List.iter (fun (typed : Reader_facts.typed_name) -> Hashtbl.replace typed_names typed.name_offset typed.shape) reader.typed_names;
  let typed_makes = Hashtbl.create 8 in
  List.iter (fun (made : Reader_facts.typed_make) -> Hashtbl.replace typed_makes made.made_offset made.shape) reader.typed_makes;
  let signatures = Hashtbl.create 16 in
  List.iter
    (fun (signature : Reader_facts.signature) ->
      if not (Hashtbl.mem signatures signature.function_offset) then Hashtbl.replace signatures signature.function_offset (Class_checks.function_types signature))
    reader.signatures;
  let expects =
    Long_lists.map (fun (expected : Reader_facts.expected) -> (Reader_facts.expect_span reader expected, (Tokens.get reader.tokens expected.keyword).position)) reader.expects
  in
  let walk inferred =
    let names = Hashtbl.copy typed_names in
    Hashtbl.iter (fun offset shape -> Hashtbl.replace names offset shape) inferred;
    let state =
      State.start ~tokens:reader.tokens ~classes ~typed_names:names ~typed_makes ~signatures ~expect_spans:(Long_lists.map fst expects)
        ~is_typed_program:(Judged.writes_types reader) ~written_methods ~power_literals:(power_literals reader) ~loans ~bare_items
    in
    Typing_walk.program state resolved.tree;
    state
  in
  let rec settled inferred =
    let state = walk inferred in
    let grown = Hashtbl.copy inferred in
    List.iter
      (fun ((at : Lexer.source_position), variable) ->
        match State.variable_binding state variable with
        | Local Literal when not (Hashtbl.mem grown at.offset || Hashtbl.mem state.literal_free variable) -> (
          let given = Hashtbl.find_opt state.literal_given variable in
          let reads = Option.value ~default:[] (Hashtbl.find_opt state.literal_wanted variable) in
          match given with
          | Some { widest = Apart _; _ } -> ()
          | Some ({ widest = Meets written; _ } as before) -> (
            match settled_shape ~writes:[ written ] ~reads with
            | Some shape -> Hashtbl.replace grown at.offset shape
            | None -> Hashtbl.replace state.literal_given variable { before with widest = Apart (written, List.hd reads) })
          | None -> (
            match settled_shape ~writes:[] ~reads with
            | Some shape -> Hashtbl.replace grown at.offset shape
            | None -> if reads = [] && Hashtbl.mem state.untyped_declared variable then Hashtbl.replace grown at.offset Kava_types.Number))
        | _ -> ())
      state.declared;
    if Hashtbl.length grown > Hashtbl.length inferred then settled grown else state
  in
  let state = settled (Hashtbl.create 8) in
  let flat = flattened state in
  let unmet = List.find_opt (fun ((span : Edits.span), _) -> not (Hashtbl.mem state.expects_met span.start)) expects in
  match (flat.faults, unmet, flat.coercion_faults) with
  | fault :: _, _, _ -> Error fault
  | [], Some (_, at), _ -> Error (refusal Typing_texts.unmet_expect_refusal at)
  | [], None, fault :: _ -> Error fault
  | [], None, [] -> (
    match Typing_hold_words.refusal reader resolved state with Some refused -> Error refused | None -> Ok (proved_tables reader state flat))

let proved_program ?(loans = []) ?(bare_items = []) (reader : Reader_facts.t) (resolved : Resolve.resolved_program) ~written_methods =
  match reserved_name_refusal reader with
  | Some refused -> Error refused
  | None when not (Judged.is_judged reader) -> ( match unjudged_power_refusal reader with Some refused -> Error refused | None -> Ok nothing_proved)
  | None -> ( match Class_checks.checked_classes reader resolved with Error refused -> Error refused | Ok classes -> walked reader resolved ~written_methods ~loans ~bare_items classes)
