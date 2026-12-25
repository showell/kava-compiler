type node = An_expression of Ast.expression | A_statement of Ast.statement | A_pattern of Ast.pattern | A_write of Ast.write

let iter visit (statements_given : Ast.statement list) =
  let elements items pending =
    List.fold_left (fun pending (item : Ast.element) -> match item with Single inner | Spread (inner, _) -> An_expression inner :: pending) pending items
  in
  let target (aimed : Ast.target) pending =
    match aimed with
    | To_name _ -> pending
    | To_member (receiver, _) -> An_expression receiver :: pending
    | To_index { receiver; key; _ } -> An_expression receiver :: An_expression key :: pending
  in
  let defaulted (item : Ast.defaulted_pattern) pending =
    let pending = A_pattern item.pattern :: pending in
    match item.default with Some value -> An_expression value :: pending | None -> pending
  in
  let pattern_rest (rest : Ast.pattern option) pending = match rest with Some inner -> A_pattern inner :: pending | None -> pending in
  let statements items pending = List.fold_left (fun pending item -> A_statement item :: pending) pending items in
  let function_parts : 'name. 'name Ast.function_shape -> node list -> node list =
   fun definition pending ->
    let pending = statements definition.statements pending in
    match Ast.parameter_binding definition.parameters with
    | Plain -> pending
    | Patterned { items; rest } -> pattern_rest rest (List.fold_left (fun pending item -> defaulted item pending) pending items)
  in
  let optional (code : Ast.expression option) pending = match code with Some inner -> An_expression inner :: pending | None -> pending in
  let rec walk (pending : node list) =
    match pending with
    | [] -> ()
    | (An_expression code as node) :: rest -> visit node; walk (expression_parts code rest)
    | (A_statement code as node) :: rest -> visit node; walk (statement_parts code rest)
    | (A_pattern code as node) :: rest -> visit node; walk (pattern_parts code rest)
    | (A_write code as node) :: rest -> visit node; walk (write_parts code rest)
  and expression_parts (code : Ast.expression) rest =
    match code with
    | Number _ | Text _ | Boolean _ | Null | Undefined | Name _ -> rest
    | Template (_, parts, _) -> List.fold_left (fun pending part -> An_expression part :: pending) rest parts
    | Array_lit (items, _) -> elements items rest
    | Object_lit (parts, _) ->
      List.fold_left
        (fun pending (part : Ast.object_part) -> match part with Field property -> An_expression property.value :: pending | Object_spread (inner, _) -> An_expression inner :: pending)
        rest parts
    | Unary { operand; _ } -> An_expression operand :: rest
    | Binary { left; right; _ } | Logical (_, left, right) | Instance_of (left, right, _, _) -> An_expression left :: An_expression right :: rest
    | Conditional (test, yes, no) -> An_expression test :: An_expression yes :: An_expression no :: rest
    | Member { receiver; _ } | Optional_member { receiver; _ } -> An_expression receiver :: rest
    | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> An_expression receiver :: An_expression key :: rest
    | Call { callee; arguments; _ } | Optional_call { callee; arguments; _ } | New (callee, arguments, _, _) ->
      An_expression callee :: elements arguments rest
    | Chain inner | Instance (_, inner) -> An_expression inner :: rest
    | Function definition -> function_parts definition rest
    | Written _ -> .
  and write_parts (code : Ast.write) rest =
    match code with
    | Assign { target = aimed; value; _ } -> target aimed (An_expression value :: rest)
    | Update { target = aimed; _ } -> target aimed rest
    | Destructure (bound, value, _) -> A_pattern bound :: An_expression value :: rest
  and statement_parts (code : Ast.statement) rest =
    match code with
    | Expression inner | Return inner | Throw (inner, _) -> An_expression inner :: rest
    | Effect w -> A_write w :: rest
    | Declare (_, declarators) ->
      List.fold_left (fun pending (declarator : Ast.declarator) -> A_pattern declarator.pattern :: optional declarator.init pending) rest declarators
    | Function_declaration { definition; _ } -> function_parts definition rest
    | If (test, yes, no) -> An_expression test :: A_statement yes :: A_statement no :: rest
    | While loop -> An_expression loop.test :: A_statement loop.body :: rest
    | For loop ->
      let after_update = A_statement loop.body :: rest in
      let after_test = match loop.update with Some (Stepped_by w) -> A_write w :: after_update | Some (Evaluated inner) -> An_expression inner :: after_update | None -> after_update in
      A_statement loop.init :: optional loop.test after_test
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
  walk (statements statements_given [])
