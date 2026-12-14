(* The check that an `expect` only reads: expects_read_only.mli says what it
   refuses. Roc oracle: KavaOwnershipExpects, which reads a method call from
   its tokens alone (`.` or `?.`, a name, `(`); here a method call is read
   from the tree, so every form of it is caught. *)

let is_writing_operator operator : bool =
  match operator with
  | "=" | "+=" | "-=" | "*=" | "/=" | "%=" | "**=" | "<<=" | ">>=" | ">>>=" | "&=" | "|=" | "^=" | "&&=" | "||=" | "??=" | "++" | "--" -> true
  | _ -> false

(* What the token at [at] writes, worded for the refusal, if it writes. *)
let written (tokens : Tokens.t) at =
  match (Tokens.get tokens at).kind with
  | Punct operator when is_writing_operator operator -> Some ("`" ^ operator ^ "`")
  | Name ("own" | "inout" as word) -> Some ("`" ^ word ^ "`")
  | _ -> None

(* What a call of [callee] may change, worded for the refusal, and the
   offset of the token that names its method (a `.`, a `?.` or a `[`). *)
let method_called (callee : Ast.expression) =
  let changing method_name (at : Lexer.source_position) =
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

type pending = An_expression of Ast.expression | A_statement of Ast.statement | A_pattern of Ast.pattern

(* Every method call in the program's top-level statements, functions
   written in them included, by the offset of the token that names its
   method: what it may change. A worklist, so a chain as long as the
   program never deepens the stack. *)
let method_calls (program : Ast.program) =
  let found = Hashtbl.create 16 in
  let elements items pending =
    List.fold_left (fun pending (item : Ast.element) -> match item with Single inner | Spread (inner, _) -> An_expression inner :: pending) pending items
  in
  let target (aimed : Ast.target) pending =
    match aimed with
    | To_name _ -> pending
    | To_member (receiver, _) -> An_expression receiver :: pending
    | To_index (receiver, key) -> An_expression receiver :: An_expression key :: pending
  in
  let defaulted (item : Ast.defaulted_pattern) pending =
    let pending = A_pattern item.pattern :: pending in
    match item.default with Some value -> An_expression value :: pending | None -> pending
  in
  let pattern_rest (rest : Ast.pattern option) pending = match rest with Some inner -> A_pattern inner :: pending | None -> pending in
  let statements items pending = List.fold_left (fun pending item -> A_statement item :: pending) pending items in
  let function_parts : 'name. 'name Ast.function_shape -> pending list -> pending list =
   fun definition pending ->
    let pending = statements definition.statements pending in
    match definition.parameters.binding with
    | Plain -> pending
    | Patterned { items; rest } -> pattern_rest rest (List.fold_left (fun pending item -> defaulted item pending) pending items)
  in
  let optional (code : Ast.expression option) pending = match code with Some inner -> An_expression inner :: pending | None -> pending in
  let rec walk (pending : pending list) =
    match pending with
    | [] -> ()
    | An_expression code :: rest -> walk (expression_parts code rest)
    | A_statement code :: rest -> walk (statement_parts code rest)
    | A_pattern code :: rest -> walk (pattern_parts code rest)
  and expression_parts (code : Ast.expression) rest =
    match code with
    | Number _ | Text _ | Boolean _ | Null | Undefined | Name _ -> rest
    | Template (_, parts, _) -> List.fold_left (fun pending part -> An_expression part :: pending) rest parts
    | Array_lit (items, _) -> elements items rest
    | Object_lit parts ->
      List.fold_left
        (fun pending (part : Ast.object_part) -> match part with Field property -> An_expression property.value :: pending | Object_spread (inner, _) -> An_expression inner :: pending)
        rest parts
    | Unary { operand; _ } -> An_expression operand :: rest
    | Binary { left; right; _ } | Logical (_, left, right) | Instance_of (left, right, _, _) -> An_expression left :: An_expression right :: rest
    | Conditional (test, yes, no) -> An_expression test :: An_expression yes :: An_expression no :: rest
    | Assign { target = aimed; value; _ } -> target aimed (An_expression value :: rest)
    | Update { target = aimed; _ } -> target aimed rest
    | Member { receiver; _ } | Optional_member { receiver; _ } -> An_expression receiver :: rest
    | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> An_expression receiver :: An_expression key :: rest
    | Call { callee; arguments; _ } | Optional_call { callee; arguments; _ } | New (callee, arguments, _) ->
      (match method_called callee with Some (offset, what) -> if not (Hashtbl.mem found offset) then Hashtbl.add found offset what | None -> ());
      An_expression callee :: elements arguments rest
    | Chain inner | Instance (_, inner) -> An_expression inner :: rest
    | Function definition -> function_parts definition rest
    | Destructure (bound, value, _) -> A_pattern bound :: An_expression value :: rest
  and statement_parts (code : Ast.statement) rest =
    match code with
    | Expression inner | Return inner | Throw (inner, _) -> An_expression inner :: rest
    | Declare (_, declarators) ->
      List.fold_left (fun pending (declarator : Ast.declarator) -> A_pattern declarator.pattern :: optional declarator.init pending) rest declarators
    | Function_declaration { definition; _ } -> function_parts definition rest
    | If (test, yes, no) -> An_expression test :: A_statement yes :: A_statement no :: rest
    | While loop -> An_expression loop.test :: A_statement loop.body :: rest
    | For loop -> A_statement loop.init :: optional loop.test (optional loop.update (A_statement loop.body :: rest))
    | For_of loop -> A_pattern loop.pattern :: An_expression loop.iterable :: A_statement loop.body :: rest
    | Block_statement inner -> statements inner.statements rest
    | Try tried ->
      let rest = statements tried.block.statements rest in
      let rest =
        match tried.handler with
        | Some clause -> statements clause.body.statements (match clause.bound with Some (bound, _) -> A_pattern bound :: rest | None -> rest)
        | None -> rest
      in
      (match tried.finalizer with Some final_block -> statements final_block.statements rest | None -> rest)
    | Switch switched ->
      An_expression switched.discriminant
      :: List.fold_left (fun pending (case : Ast.case) -> optional case.test (statements case.statements pending)) rest switched.cases
    | Labelled (_, inner) -> A_statement inner :: rest
    | Break _ | Continue _ | Empty -> rest
  and pattern_parts (code : Ast.pattern) rest =
    match code with
    | Leaf aimed -> target aimed rest
    | Array_pattern (items, more) ->
      pattern_rest more (List.fold_left (fun pending (item : Ast.array_item) -> match item with Item inner -> defaulted inner pending | Hole -> pending) rest items)
    | Object_pattern (properties, more) ->
      pattern_rest more (List.fold_left (fun pending (property : Ast.property_pattern) -> defaulted property.value pending) rest properties)
  in
  walk (statements program.statements []);
  found

let expects_read_only (reader : Reader_facts.t) (program : Ast.program) =
  let tokens = reader.tokens in
  let calls = lazy (method_calls program) in
  let writing at =
    match written tokens at with
    | Some what -> Some what
    | None -> Hashtbl.find_opt (Lazy.force calls) (Tokens.start_offset tokens at)
  in
  let rec scan at (past : Tokens.index) =
    if at >= past then None
    else match writing at with Some what -> Some (at, what) | None -> scan (Tokens.next at) past
  in
  let rec each (expects : Reader_facts.expected list) =
    match expects with
    | [] -> Ok ()
    | expected :: rest -> (
      match scan (Tokens.next expected.keyword) (Tokens.next expected.semicolon) with
      | Some (at, what) ->
        Error { Refusal.rule = Expects; why = "an `expect` only reads, so it can't hold " ^ what; position = (Tokens.get tokens at).position }
      | None -> each rest)
  in
  each reader.expects
