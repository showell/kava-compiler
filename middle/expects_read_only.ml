let is_writing_operator operator : bool =
  match operator with
  | "=" | "+=" | "-=" | "*=" | "/=" | "%=" | "**=" | "<<=" | ">>=" | ">>>=" | "&=" | "|=" | "^=" | "&&=" | "||=" | "??=" | "++" | "--" -> true
  | _ -> false

let written (tokens : Tokens.t) at =
  match (Tokens.get tokens at).kind with
  | Punct operator when is_writing_operator operator -> Some ("`" ^ operator ^ "`")
  | Name ("own" | "inout" as word) -> Some ("`" ^ word ^ "`")
  | _ -> None

let method_called (callee : Ast.expression) =
  let changing method_name (at : Source_position.t) =
    if Ownership_holds.is_changing_method method_name then Some (at.offset, "`." ^ method_name ^ "(...)`, which changes what it is called on")
    else None
  in
  let rec read (callee : Ast.expression) =
    match callee with
    | Chain inner -> read inner
    | Member { key; position; _ } | Optional_member { key; position; _ } -> changing key position
    | Index { key = Text key | Template ([ key ], [], _); position; _ } | Optional_index { key = Text key | Template ([ key ], [], _); position; _ } ->
      changing key position
    | Index { key = Number _; _ } | Optional_index { key = Number _; _ } -> None
    | Index { position; _ } | Optional_index { position; _ } ->
      Some (position.offset, "a method called by a computed key (`[...](...)`), which may change what it is called on")
    | _ -> None
  in
  read callee

let method_calls (program : Ast.program) =
  let found = Hashtbl.create 16 in
  Tree_nodes.iter
    (fun node ->
      match node with
      | An_expression (Call { callee; _ } | Optional_call { callee; _ } | New (callee, _, _, _)) -> (
        match method_called callee with Some (offset, what) -> if not (Hashtbl.mem found offset) then Hashtbl.add found offset what | None -> ())
      | An_expression _ | A_statement _ | A_pattern _ | A_write _ -> ())
    program.statements;
  found

let spans (program : 'w Ast.source_written_program) =
  List.filter_map (fun (item : 'w Ast.source_item) -> match item with Expect { span; _ } -> Some span | Statement _ | Type_alias _ -> None) program.items

let refusal (reader : Reader_facts.t) ~writing (spans : Ast.span list) =
  let tokens = reader.tokens in
  let index offset =
    match Tokens.index_at_offset tokens offset with
    | Some index -> index
    | None -> invalid_arg (Printf.sprintf "Expects_read_only: no token starts an expect's byte %d" offset)
  in
  let rec scan at (past : Tokens.index) =
    if at >= past then None
    else match writing at with Some what -> Some (at, what) | None -> scan (Tokens.next at) past
  in
  let rec each (spans : Ast.span list) =
    match spans with
    | [] -> Ok ()
    | span :: rest -> (
      let keyword = index span.start_offset in
      let semicolon = index (span.end_offset - 1) in
      match scan (Tokens.next keyword) (Tokens.next semicolon) with
      | Some (at, what) ->
        Error { Refusal.rule = Expects; why = "an `expect` only reads, so it can't hold " ^ what; position = (Tokens.get tokens at).position }
      | None -> each rest)
  in
  each spans

let writes_refused (reader : Reader_facts.t) (program : 'w Ast.source_written_program) = refusal reader ~writing:(written reader.tokens) (spans program)

let expects_read_only (reader : Reader_facts.t) (program : Ast.written_program) =
  let calls = method_calls (Ast.as_block program) in
  refusal reader ~writing:(fun at -> Hashtbl.find_opt calls (Tokens.start_offset reader.tokens at)) (spans program)
