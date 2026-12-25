open Ast

exception Inside of Source_position.t * string

let found (w : js_write) =
  let what = match w with Update _ -> "a step" | Assign _ | Destructure _ -> "an assignment" in
  raise (Inside (Ast_places.write_place w, Printf.sprintf "`%s` is %s inside an expression: write it as a statement of its own, then use what it sets" (Expression_text.js_write_spelling w) what))

let rec block (given : js_block) : block = { statements = Long_lists.map statement given.statements; scope = given.scope; captures = given.captures }

and statement (given : js_statement) : statement =
  match given with
  | Expression tree -> Expression (expression tree)
  | Effect w -> Effect (write w)
  | Declare (binding, declarators) -> Declare (binding, Long_lists.map declarator declarators)
  | Function_declaration declared -> Function_declaration { definition = function_shape declared.definition; slot = declared.slot }
  | If (test, yes, no) ->
    let test = expression test in
    let yes = statement yes in
    If (test, yes, statement no)
  | While loop ->
    let test = expression loop.test in
    While { test; body = statement loop.body; order = loop.order; labels = loop.labels }
  | For loop ->
    let init = statement loop.init in
    let test = Option.map expression loop.test in
    let update = Option.map loop_update loop.update in
    let body = statement loop.body in
    For { labels = loop.labels; names = loop.names; base = loop.base; init; test; update; body; captures = loop.captures }
  | For_of loop ->
    let pattern = pattern loop.pattern in
    let iterable = expression loop.iterable in
    let body = statement loop.body in
    For_of { labels = loop.labels; binding = loop.binding; pattern; written = loop.written; names = loop.names; base = loop.base; iterable; body; captures = loop.captures; position = loop.position }
  | Block_statement inner -> Block_statement (block inner)
  | Return tree -> Return (expression tree)
  | Throw (tree, site) -> Throw (expression tree, site)
  | Try { block = tried; handler; finalizer } ->
    let tried = block tried in
    let handler =
      Option.map
        (fun (clause : js_catch_clause) : catch_clause ->
          let bound = Option.map (fun (bound, declared) -> (pattern bound, declared)) clause.bound in
          { bound; body = block clause.body; captures = clause.captures; position = clause.position })
        handler
    in
    Try { block = tried; handler; finalizer = Option.map block finalizer }
  | Switch { discriminant; cases; scope; captures } ->
    let discriminant = expression discriminant in
    let cases =
      Long_lists.map
        (fun (c : js_case) : case ->
          let test = Option.map expression c.test in
          { test; statements = Long_lists.map statement c.statements })
        cases
    in
    Switch { discriminant; cases; scope; captures }
  | Labelled (label, body) -> Labelled (label, statement body)
  | Break label -> Break label
  | Continue label -> Continue label
  | Empty -> Empty

and loop_update (given : js_loop_update) : loop_update = match given with Stepped_by w -> Stepped_by (write w) | Evaluated tree -> Evaluated (expression tree)

and write (given : js_write) : write =
  match given with
  | Assign a ->
    let target = target a.target in
    Assign { target; operator = a.operator; value = expression a.value; position = a.position; operator_position = a.operator_position; span = a.span }
  | Update u -> Update { target = target u.target; step = u.step; position = u.position; operator_position = u.operator_position; span = u.span }
  | Destructure (assigned, value, site) ->
    let assigned = pattern assigned in
    Destructure (assigned, expression value, site)

and declarator (given : js_declarator) : declarator =
  let pattern = pattern given.pattern in
  { pattern; written = given.written; init = Option.map expression given.init; position = given.position }

and function_shape : 'name. 'name js_function_shape -> 'name function_shape =
 fun given ->
  let parameters = parameters given.parameters in
  { name = given.name; parameters; result = given.result; locals = given.locals; base = given.base; statements = Long_lists.map statement given.statements;
    captures = given.captures; form = given.form; position = given.position; number = given.number }

and parameters (given : js_parameters) : parameters =
  let each (parameter : js_parameter) : parameter =
    match parameter with
    | Named_parameter { name; slot; position; written; default } -> Named_parameter { name; slot; position; written; default = Option.map expression default }
    | Destructured_parameter { pattern = bound; written; default } -> Destructured_parameter { pattern = pattern bound; written; default = Option.map expression default }
  in
  let rest (given : js_rest) : rest =
    match given with Named_rest { name; slot; position; written } -> Named_rest { name; slot; position; written } | Destructured_rest { pattern = bound; written } -> Destructured_rest { pattern = pattern bound; written }
  in
  { each = Long_lists.map each given.each; rest = Option.map rest given.rest }

and defaulted (given : js_defaulted_pattern) : defaulted_pattern =
  let pattern = pattern given.pattern in
  { pattern; default = Option.map expression given.default }

and pattern (given : js_pattern) : pattern =
  match given with
  | Leaf t -> Leaf (target t)
  | Array_pattern (items, rest) ->
    let items = Long_lists.map (fun (item : js_array_item) : array_item -> match item with Hole -> Hole | Item d -> Item (defaulted d)) items in
    Array_pattern (items, Option.map pattern rest)
  | Object_pattern (properties, rest) ->
    let properties = Long_lists.map (fun (p : js_property_pattern) : property_pattern -> { key = p.key; value = defaulted p.value }) properties in
    Object_pattern (properties, Option.map pattern rest)

and target (given : js_target) : target =
  match given with
  | To_name (name, slot, site) -> To_name (name, slot, site)
  | To_member (receiver, key) -> To_member (expression receiver, key)
  | To_index i ->
    let receiver = expression i.receiver in
    To_index { receiver; key = expression i.key; position = i.position; span = i.span }

and element (given : js_element) : element = match given with Single tree -> Single (expression tree) | Spread (tree, site) -> Spread (expression tree, site)

and expression (tree : js_expression) : expression =
  let rec down (tree : js_expression) (above : (expression -> expression) list) : expression =
    let up foot = List.fold_left (fun built rebuild -> rebuild built) foot above in
    match tree with
    | Binary b -> down b.left ((fun left -> Binary { operator = b.operator; left; right = expression b.right; position = b.position; span = b.span }) :: above)
    | Logical (operator, left, right) -> down left ((fun left -> Logical (operator, left, expression right)) :: above)
    | Member m -> down m.receiver ((fun receiver -> Member { receiver; key = m.key; position = m.position; span = m.span }) :: above)
    | Index i -> down i.receiver ((fun receiver -> Index { receiver; key = expression i.key; position = i.position; span = i.span }) :: above)
    | Call c -> down c.callee ((fun callee -> Call { callee; arguments = Long_lists.map element c.arguments; position = c.position; span = c.span }) :: above)
    | Optional_member m -> down m.receiver ((fun receiver -> Optional_member { receiver; key = m.key; position = m.position; span = m.span }) :: above)
    | Optional_index i -> down i.receiver ((fun receiver -> Optional_index { receiver; key = expression i.key; position = i.position; span = i.span }) :: above)
    | Optional_call c ->
      down c.callee ((fun callee -> Optional_call { callee; arguments = Long_lists.map element c.arguments; position = c.position; span = c.span }) :: above)
    | Chain inner -> down inner ((fun inner -> Chain inner) :: above)
    | Number (value, spelling, site) -> up (Number (value, spelling, site))
    | Text text -> up (Text text)
    | Boolean truth -> up (Boolean truth)
    | Null -> up Null
    | Undefined -> up Undefined
    | Template (texts, parts, places) -> up (Template (texts, Long_lists.map expression parts, places))
    | Name (name, slot, site) -> up (Name (name, slot, site))
    | Array_lit (items, position) -> up (Array_lit (Long_lists.map element items, position))
    | Object_lit (parts, position) ->
      up
        (Object_lit
           ( Long_lists.map
               (fun (part : js_object_part) : object_part ->
                 match part with Field p -> Field { key = p.key; value = expression p.value } | Object_spread (spread, site) -> Object_spread (expression spread, site))
               parts,
             position ))
    | Unary u -> up (Unary { operator = u.operator; operand = expression u.operand; position = u.position; span = u.span })
    | Conditional (test, yes, no) ->
      let test = expression test in
      let yes = expression yes in
      up (Conditional (test, yes, expression no))
    | Written (Nested w) -> found w
    | Function definition -> up (Function (function_shape definition))
    | New (callee, arguments, made, site) ->
      let callee = expression callee in
      up (New (callee, Long_lists.map element arguments, made, site))
    | Instance (classes, methods) -> up (Instance (classes, expression methods))
    | Instance_of (value, class_expression, name, site) ->
      let value = expression value in
      up (Instance_of (value, expression class_expression, name, site))
  in
  down tree []

let item (given : js_item) : item =
  match given with
  | Statement each -> Statement (statement each)
  | Expect expected -> Expect { condition = expression expected.condition; position = expected.position; span = expected.span }
  | Type_alias { name; body; position } -> Type_alias { name; body; position }

let written_program (given : js_written_program) : written_program = { items = Long_lists.map item given.items; scope = given.scope; captures = given.captures }

let kava_tree (resolved : Resolve.js_resolved_program) : (Resolve.resolved_program, Refusal.t) result =
  match written_program resolved.tree with
  | tree -> Ok (Resolve.with_tree resolved tree)
  | exception Inside (position, why) -> Error { Refusal.rule = One_effect; why; position }
