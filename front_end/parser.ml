open Roc
open Try_syntax
open Parser_basics

exception Fault of Lexer.fault

module Name_set = Set.Make (String)

let or_fault = function Ok value -> value | Error fault -> raise (Fault fault)

let refuse_here parser why = raise (Fault (fault_here parser why))

let written_fault parser (fault : Written_type.fault) = raise (Fault (fault_at (Written_type.position_at parser.tokens fault.at) fault.why))

let nested parser step =
  if parser.depth >= nesting_limit then
    refuse_here parser ("unsupported: nesting deeper than " ^ string_of_int nesting_limit ^ " levels (each statement or expression inside another is a level; `function () { return x; }` is two)");
  let value, after = step { parser with depth = parser.depth + 1 } in
  (value, { after with depth = parser.depth })

type jump = Breaking | Continuing

type pattern_mode = Declaring | Assigning

type operator_spelling = { punct : string; operator : Operators.binary_operator }

type unary_prefix = Operator of Operators.unary_operator | Prefixed of Operators.step

let assignment_operator (kind : Lexer.token_kind) : Ast.assignment_operator option =
  match kind with
  | Punct "=" -> Some Set
  | Punct "+=" -> Some (Combine Add)
  | Punct "-=" -> Some (Combine Subtract)
  | Punct "*=" -> Some (Combine Multiply)
  | Punct "/=" -> Some (Combine Divide)
  | Punct "%=" -> Some (Combine Remainder)
  | Punct "**=" -> Some (Combine Power)
  | Punct "<<=" -> Some (Combine Shift_left)
  | Punct ">>=" -> Some (Combine Shift_right)
  | Punct ">>>=" -> Some (Combine Shift_right_unsigned)
  | Punct "&=" -> Some (Combine Bit_and)
  | Punct "|=" -> Some (Combine Bit_or)
  | Punct "^=" -> Some (Combine Bit_exclusive_or)
  | Punct "&&=" -> Some (Logically And)
  | Punct "||=" -> Some (Logically Or)
  | Punct "??=" -> Some (Logically Nullish)
  | _ -> None

let node_span (first : state) (after : state) : Ast.span = { start_offset = (current_position first).offset; end_offset = consumed_end after }

let binary_level parser (operators : operator_spelling list) operand : Ast.js_expression * state =
  let rec more built state =
    let current = current_token state in
    match List.find_opt (fun spelled -> current.kind = Punct spelled.punct) operators with
    | Some spelled ->
      let right, after = operand (next_state state) in
      more (Ast.Binary { operator = spelled.operator; left = built; right; position = current.position; span = node_span parser after }) after
    | None -> (built, state)
  in
  let first, after = operand parser in
  more first after

let check_power_operand ~start ~operand =
  let is_literal : bool = match (operand : Ast.js_expression) with Number _ | Unary { operator = Negate; operand = Number _; _ } -> true | _ -> false in
  let rec past_signs state = if is_punct state "(" || is_punct state "-" then past_signs (next_state state) else state in
  let state = past_signs start in
  match (current_token state).kind with
  | Number (number, Decimal) when is_literal && Float.floor number = number ->
    refuse_here state ("`**` takes a whole number spelled as an integer: write `" ^ Number_text.number_text number ^ "`, with no decimal point or exponent")
  | _ -> ()

let assignment_target (tree : Ast.js_expression) position : Ast.js_target =
  let refuse why = raise (Fault (fault_at position why)) in
  match tree with
  | Name (text, slot, name_position) -> To_name (text, slot, name_position)
  | Member { receiver; key; _ } -> To_member (receiver, key)
  | Index { receiver; key; position; span } -> To_index { receiver; key; position; span }
  | Array_lit _ | Object_lit _ -> refuse "unsupported: destructuring"
  | Chain _ -> refuse "SyntaxError: Invalid left-hand side in assignment"
  | _ -> refuse "this can't be assigned to"

let with_name_given (tree : Ast.js_expression) name : Ast.js_expression =
  match tree with
  | Function ({ name = None; _ } as definition) -> Function { definition with name = Some name }
  | _ -> tree

let with_pattern_name (tree : Ast.js_expression) (bound : Ast.js_pattern) = match bound with Leaf (To_name (name, _, _)) -> with_name_given tree name | _ -> tree

let is_leaf (bound : Ast.js_pattern) : bool = match bound with Leaf _ -> true | _ -> false

let jump parser jumping : Ast.js_statement * state =
  let onward = next_state parser in
  let found = current_token onward in
  let label, after =
    match found.kind with
    | Name text when found.before = Same_line && not (is_reserved text) -> (Some text, next_state onward)
    | _ -> (None, onward)
  in
  let encloses enclosure = List.mem enclosure parser.enclosing in
  (match (jumping, label) with
   | Breaking, None when (not (encloses Looping)) && not (encloses Switching) -> refuse_here parser "SyntaxError: Illegal break statement"
   | Continuing, None when not (encloses Looping) -> refuse_here parser "SyntaxError: Illegal continue statement: no surrounding iteration statement"
   | Continuing, Some name when encloses (Block_label name) ->
     refuse_here parser ("SyntaxError: Illegal continue statement: '" ^ name ^ "' does not denote an iteration statement")
   | _, Some name when (not (encloses (Loop_label name))) && not (encloses (Block_label name)) ->
     refuse_here parser ("SyntaxError: Undefined label '" ^ name ^ "'")
   | _ -> ());
  let ended = or_fault (end_of_statement after) in
  let numbered = Option.map (label_number parser.enclosing) label in
  let jumped = match jumping with Breaking -> Ast.Break numbered | Continuing -> Ast.Continue numbered in
  (jumped, ended)

let rec statement parser : Ast.js_statement * state = nested parser statement_form

and statement_form parser : Ast.js_statement * state =
  if is_alias_start parser then refuse_here parser (Shared_refusal.refusal_text (Alias_in_block (alias_name parser)))
  else begin
    or_fault (refuse_unsupported_word parser);
    let current = current_token parser in
    match current.kind with
    | Punct "{" ->
      let body, after = block parser in
      (Ast.Block_statement body, after)
    | Punct ";" -> (Ast.Empty, next_state parser)
    | Name "let" -> declaration parser Ast.Let
    | Name "const" -> declaration parser Ast.Const
    | Name "own" when is_owned_declaration_start parser -> owned_declaration (next_state parser)
    | Name "function" -> function_declaration parser
    | Name "if" -> if_statement parser
    | Name "while" ->
      let test, closed = parenthesized (next_state parser) in
      let clauses, after_clauses = loop_clauses closed in
      let body, after = body_statement (state_inside after_clauses Looping) in
      (Ast.While { test = test; body = body; order = Test_first clauses; labels = [] }, state_outside ~inner:after ~outer:parser)
    | Name "do" ->
      let body, after_body = body_statement (state_inside (next_state parser) Looping) in
      if not (is_word after_body "while") then refuse_here after_body "expected `while` after a `do` loop's body";
      let test, closed = parenthesized (next_state (state_outside ~inner:after_body ~outer:parser)) in
      let ended = if is_punct closed ";" then next_state closed else closed in
      (Ast.While { test = test; body = body; order = Test_after; labels = [] }, ended)
    | Name text when (next_token parser).kind = Punct ":" && not (is_reserved text) -> labelled_statement parser text
    | Name "for" -> loop_statement parser
    | Name "return" ->
      let onward = next_state parser in
      let next = current_token onward in
      if is_punct onward ";" || is_punct onward "}" || next.kind = End || next.before = New_line then (Ast.Return Ast.Undefined, or_fault (end_of_statement onward))
      else
        let value, after = expression onward in
        (Ast.Return value, or_fault (end_of_statement after))
    | Name "switch" -> switch_statement parser
    | Name "break" -> jump parser Breaking
    | Name "continue" -> jump parser Continuing
    | _ ->
      let value, after = expression parser in
      (Ast.js_statement_made value, or_fault (end_of_statement after))
  end

and statements_until parser ~closes ~unended : Ast.js_statement list * state =
  let rec more parser listed =
    if closes parser then (List.rev listed, parser)
    else if is_end parser then refuse_here parser unended
    else
      let each, after = statement parser in
      more after (each :: listed)
  in
  more parser []

and block parser : Ast.js_block * state =
  let functions_before = parser.functions in
  let opened = or_fault (expect_punct parser "{") in
  let statements, closing = statements_until opened ~closes:(fun state -> is_punct state "}") ~unended:"a block that never ends (expected `}`)" in
  let scope = Option.map Ast.parsed_scope (or_fault (Scope_layout.statements_scope statements)) in
  ({ statements = statements; scope; captures = capture_since closing functions_before }, next_state closing)

and is_owned_declaration_start parser : bool =
  is_word parser "own" && (next_token parser).before = Lexer.Same_line && match (next_token parser).kind with Name ("let" | "const") -> true | _ -> false

and body_statement parser : Ast.js_statement * state =
  if is_word parser "let" || is_word parser "const" || is_owned_declaration_start parser then
    refuse_here parser "SyntaxError: Lexical declaration cannot appear in a single-statement context"
  else if is_word parser "function" then
    refuse_here parser "unsupported: a function declared as the lone body of `if`, `while` or `for` (put it in a block)"
  else statement parser

and parenthesized parser : Ast.js_expression * state =
  let opened = or_fault (expect_punct parser "(") in
  let test, after = expression opened in
  (test, or_fault (expect_punct after ")"))

and function_body parser ~name ~parameters ~result ~cost ~contract ~position ~functions_before : Ast.js_function_definition * state =
  let body, after = block { parser with enclosing = [] } in
  let locals = or_fault (Scope_layout.scope_names (Ast.parameter_names parameters) body.statements) in
  let definition : Ast.js_function_definition =
    { name = name; parameters = parameters; result; cost; contract; locals; base = Binding.unminted;
      statements = body.statements; captures = capture_since after functions_before;
      position = position; number = after.next_number }
  in
  (definition, { after with functions = after.functions + 1; next_number = after.next_number + 1; enclosing = parser.enclosing })

and written_type parser : Written_type.t * state =
  match Written_type.read parser.tokens parser.token_index with
  | Ok reading -> (reading.read, { parser with token_index = reading.next })
  | Error fault -> written_fault parser fault

and written_after parser : Written_type.t option * state =
  if is_punct parser ":" then
    let written, after = written_type (next_state parser) in
    (Some written, after)
  else (None, parser)

and result_after parser : Ast.result_type * state =
  if is_punct parser ":" && (next_token parser).kind = Name "void" then (Ast.Void_said, next_state (next_state parser))
  else
    match written_after parser with
    | Some written, after -> (Ast.Typed_said written, after)
    | None, after -> (Ast.Unsaid, after)

and parameter_list parser : Ast.js_parameters * state =
  let rec more state ~seen ~each ~rest =
    if is_punct state ")" then (({ each = List.rev each; rest } : Ast.js_parameters), next_state state)
    else begin
      let hold, state = parameter_hold state in
      let rests = is_punct state "..." in
      let bound, after_bound = pattern (if rests then next_state state else state) Declaring in
      let owned : bool = hold = Some Ast.Own in
      (match (bound, hold) with
       | Leaf (To_name _), _ | _, (None | Some Ast.Own) -> ()
       | _, Some ((Ast.Lent | Ast.Inout) as held) -> refuse_here state (Shared_refusal.refusal_text (Hold_on_pattern (Ast.hold_spelling held))));
      let written, after_pattern = written_after after_bound in
      let add seen (bound : Ast.parameter_name) =
        if Name_set.mem bound.name seen then refuse_here state ("unsupported: two parameters named `" ^ bound.name ^ "`")
        else Name_set.add bound.name seen
      in
      let seen = List.fold_left add seen (Ast.pattern_bindings bound) in
      if rests then begin
        if not (is_punct after_pattern ")") then refuse_here after_pattern "SyntaxError: Rest parameter must be last formal parameter";
        let rest : Ast.js_rest =
          match bound with Leaf (To_name (name, slot, position)) -> Named_rest { name; slot; position; hold; written } | _ -> Destructured_rest { pattern = bound; owned; written }
        in
        more after_pattern ~seen ~each ~rest:(Some rest)
      end
      else
        let default, after_default = default_after after_pattern bound in
        let parameter : Ast.js_parameter =
          match bound with
          | Leaf (To_name (name, slot, position)) -> Named_parameter { name; slot; position; hold; written; default }
          | _ -> Destructured_parameter { pattern = bound; owned; written; default }
        in
        more (or_fault (after_part after_default ")" "the parameters")) ~seen ~each:(parameter :: each) ~rest
    end
  in
  more (or_fault (expect_punct parser "(")) ~seen:Name_set.empty ~each:[] ~rest:None

and parameter_hold parser : Ast.parameter_hold option * state =
  let next = next_token parser in
  let is_bound : bool =
    next.before = Lexer.Same_line && match next.kind with Name word -> not (is_infix_word word) | Punct ("{" | "[" | "...") -> true | _ -> false
  in
  match (current_token parser).kind with
  | Name "own" when is_bound -> (Some Ast.Own, next_state parser)
  | Name "lent" when is_bound -> (Some Ast.Lent, next_state parser)
  | Name "inout" when is_bound -> (Some Ast.Inout, next_state parser)
  | _ -> (None, parser)

and default_after parser bound : Ast.js_value option * state =
  if is_punct parser "=" then
    let value, after = assigned_value (next_state parser) in
    (Some (named_value value bound), after)
  else (None, parser)

and named_value (value : Ast.js_value) bound : Ast.js_value = match value with Plain_value tree -> Plain_value (with_pattern_name tree bound) | Handed_value _ -> value

and assigned_value parser : Ast.js_value * state =
  let next = next_token parser in
  let is_handover : bool =
    is_word parser "own" && next.before = Lexer.Same_line && match next.kind with Name word -> not (is_infix_word word) | _ -> false
  in
  if is_handover then begin
    let after = next_state (next_state parser) in
    let ender = current_token after in
    let is_end : bool = match ender.kind with Punct (";" | "," | ")" | "}") | End -> true | _ -> ender.before = Lexer.New_line in
    match next.kind with
    | Name word when is_end && not (is_reserved word) -> (Ast.Handed_value (Ast.Name (word, Unresolved, next.position)), after)
    | _ -> refuse_here parser (Shared_refusal.refusal_text Assigned_handover)
  end
  else
    let value, after = assignment parser in
    (Ast.Plain_value value, after)

and assignment parser : Ast.js_expression * state = nested parser assignment_form

and assignment_form parser : Ast.js_expression * state =
  if is_arrow_start parser then arrow parser
  else if is_pattern_assignment parser then begin
    let site = current_position parser in
    let bound, after_pattern = pattern parser Assigning in
    let onward = or_fault (expect_punct after_pattern "=") in
    let value, after = assigned_value onward in
    (Ast.Written (Ast.Nested (Ast.Destructure (bound, value, site))), after)
  end
  else
    let site = current_position parser in
    let left, after_left = conditional parser in
    let operator_token = current_token after_left in
    match assignment_operator operator_token.kind with
    | None -> (left, after_left)
    | Some operator ->
      let target = assignment_target left site in
      let value, after =
        if operator = Ast.Set then assigned_value (next_state after_left)
        else let value, after = assignment (next_state after_left) in (Ast.Plain_value value, after)
      in
      let value : Ast.js_value = match (value, target) with Plain_value tree, To_name (text, _, _) -> Plain_value (with_name_given tree text) | _ -> value in
      (Ast.Written (Ast.Nested (Ast.Assign { target; operator; value; position = site; operator_position = operator_token.position; span = node_span parser after })), after)

and arrow parser : Ast.js_expression * state =
  let site = current_position parser in
  let functions_before = parser.functions in
  let parameters, after_parameters =
    match (current_token parser).kind with
    | Name _ ->
      let name, after = or_fault (name_here parser "a parameter's name") in
      (({ each = [ Named_parameter { name; slot = Unresolved; position = site; hold = None; written = None; default = None } ]; rest = None } : Ast.js_parameters), after)
    | _ -> parameter_list parser
  in
  let result, after_result = result_after after_parameters in
  let onward = or_fault (expect_punct after_result "=>") in
  if is_punct onward "{" then
    let definition, after = function_body onward ~name:None ~parameters ~result ~cost:None ~contract:[] ~position:site ~functions_before in
    (Ast.Function definition, after)
  else
    let value, after = assignment onward in
    let definition : Ast.js_function_definition =
      { name = None; parameters = parameters; result; cost = None; contract = []; locals = Ast.parameter_names parameters; base = Binding.unminted;
        statements = [ Ast.Return value ]; captures = capture_since after functions_before;
        position = site; number = after.next_number }
    in
    (Ast.Function definition, { after with functions = after.functions + 1; next_number = after.next_number + 1 })

and conditional parser : Ast.js_expression * state =
  let test, after_test = logical_or parser in
  if is_punct after_test "?" then
    let yes, after_yes = assignment (next_state after_test) in
    let onward = or_fault (expect_punct after_yes ":") in
    let no, after = assignment onward in
    (Ast.Conditional (test, yes, no), after)
  else (test, after_test)

and logical_or parser : Ast.js_expression * state =
  let rec more built state =
    let operator = if is_punct state "||" then Some Operators.Or else if is_punct state "??" then Some Operators.Nullish else None in
    match operator with
    | Some operator ->
      let right, after = logical_and (next_state state) in
      more (Ast.Logical (operator, built, right)) after
    | None -> (built, state)
  in
  let first, after = logical_and parser in
  more first after

and logical_and parser : Ast.js_expression * state =
  let rec more built state =
    if is_punct state "&&" then
      let right, after = bitwise_or (next_state state) in
      more (Ast.Logical (Operators.And, built, right)) after
    else (built, state)
  in
  let first, after = bitwise_or parser in
  more first after

and bitwise_or parser = binary_level parser [ { punct = "|"; operator = Bit_or } ] bitwise_exclusive_or

and bitwise_exclusive_or parser = binary_level parser [ { punct = "^"; operator = Bit_exclusive_or } ] bitwise_and

and bitwise_and parser = binary_level parser [ { punct = "&"; operator = Bit_and } ] equality

and equality parser : Ast.js_expression * state =
  let tree, after = binary_level parser [ { punct = "==="; operator = Strict_equal }; { punct = "!=="; operator = Strict_not_equal } ] relational in
  or_fault (refuse_operator after ([ "=="; "!=" ]) "unsupported: loose equality, use `===` or `!==`");
  (tree, after)

and relational parser : Ast.js_expression * state =
  let operators =
    [ { punct = "<"; operator = Operators.Less }; { punct = "<="; operator = Less_or_equal }; { punct = ">"; operator = Greater }; { punct = ">="; operator = Greater_or_equal } ]
  in
  let tree, after = binary_level parser operators shift in
  if is_word after "in" then refuse_here after "unsupported: `in`"
  else if is_word after "instanceof" then refuse_here after "unsupported: `instanceof`"
  else (tree, after)

and shift parser =
  binary_level parser [ { punct = "<<"; operator = Shift_left }; { punct = ">>"; operator = Shift_right }; { punct = ">>>"; operator = Shift_right_unsigned } ] additive

and additive parser = binary_level parser [ { punct = "+"; operator = Add }; { punct = "-"; operator = Subtract } ] multiplicative

and multiplicative parser =
  binary_level parser [ { punct = "*"; operator = Multiply }; { punct = "/"; operator = Divide }; { punct = "%"; operator = Remainder } ] exponent

and exponent parser : Ast.js_expression * state =
  let base, after_base = unary parser in
  if is_punct after_base "**" then begin
    let site = current_position after_base in
    let raised = next_state after_base in
    let power, after = nested raised exponent in
    check_power_operand ~start:parser ~operand:base;
    check_power_operand ~start:raised ~operand:power;
    (Ast.Binary { operator = Power; left = base; right = power; position = site; span = node_span parser after }, after)
  end
  else (base, after_base)

and unary parser : Ast.js_expression * state =
  let site = current_position parser in
  let prefix =
    match (current_token parser).kind with
    | Punct "!" -> Some (Operator Not)
    | Punct "-" -> Some (Operator Negate)
    | Punct "+" -> Some (Operator Plus)
    | Name "typeof" -> Some (Operator Type_of)
    | Punct "++" -> Some (Prefixed Increment)
    | Punct "--" -> Some (Prefixed Decrement)
    | Punct "~" -> Some (Operator Bit_not)
    | _ -> None
  in
  match prefix with
  | Some (Operator operator) ->
    let operand, after = nested (next_state parser) unary in
    (Ast.Unary { operator; operand; position = site; span = node_span parser after }, after)
  | Some (Prefixed step) ->
    let operand, after = nested (next_state parser) unary in
    let target = assignment_target operand site in
    (Ast.Written (Ast.Nested (Ast.Update { target; step; position = site; operator_position = site; span = node_span parser after })), after)
  | None -> postfix parser

and postfix parser : Ast.js_expression * state =
  let tree, after = call_or_member parser in
  let current = current_token after in
  if current.before <> New_line && (current.kind = Punct "++" || current.kind = Punct "--") then
    let op = if current.kind = Punct "++" then "++" else "--" in
    refuse_here after (Printf.sprintf "a postfix `%s`: write it before what it steps, `%sx`, not `x%s`" op op op)
  else (tree, after)

and call_or_member parser : Ast.js_expression * state =
  let rec more built state ~optional =
    let current = current_token state in
    let site = current.position in
    match current.kind with
    | Punct "." ->
      let key, after = or_fault (property_name (next_state state)) in
      more (Ast.Member { receiver = built; key; position = site; span = node_span parser after }) after ~optional
    | Punct "?." -> (
      let onward = next_state state in
      match (current_token onward).kind with
      | Name text -> more (Ast.Optional_member { receiver = built; key = text; position = site; span = node_span parser (next_state onward) }) (next_state onward) ~optional:true
      | Punct "[" ->
        let key, after_key = expression (next_state onward) in
        let closed = or_fault (expect_punct after_key "]") in
        more (Ast.Optional_index { receiver = built; key; position = site; span = node_span parser closed }) closed ~optional:true
      | Punct "(" ->
        let given, after = arguments onward in
        more (Ast.Optional_call { callee = built; arguments = given; position = site; span = node_span parser after }) after ~optional:true
      | other -> refuse_here onward ("expected a property's name, `[` or `(` after `?.`, found " ^ token_text other))
    | Punct "[" ->
      let key, after_key = expression (next_state state) in
      let closed = or_fault (expect_punct after_key "]") in
      more (Ast.Index { receiver = built; key; position = site; span = node_span parser closed }) closed ~optional
    | Punct "(" ->
      let given, after = arguments state in
      more (Ast.Call { callee = built; arguments = given; position = site; span = node_span parser after }) after ~optional
    | Template_whole _ | Template_head _ -> refuse_here state "unsupported: tagged templates"
    | _ -> ((if optional then Ast.Chain built else built), state)
  in
  let first, after = primary parser in
  more first after ~optional:false

and arguments parser : Ast.js_argument list * state = listed (next_state parser) ~close:")" ~what:"an argument" ~item:argument_at

and argument_at state : Ast.js_argument * state =
  let next = next_token state in
  let is_held word : bool =
    is_word state word && next.before = Lexer.Same_line
    && match next.kind with Name name -> not (is_infix_word name) | Number _ | Text _ | Punct ("!" | "~") -> true | _ -> false
  in
  if is_held "own" || is_held "inout" then begin
    let is_own : bool = is_word state "own" in
    let after = next_state (next_state state) in
    match next.kind with
    | Name word when (is_punct after "," || is_punct after ")") && not (is_reserved word) ->
      let name = Ast.Name (word, Unresolved, next.position) in
      ((if is_own then Ast.Handed_argument name else Ast.Inout_argument name), after)
    | _ -> refuse_here state (Shared_refusal.refusal_text (if is_own then Handed_argument_name else Inout_argument_name))
  end
  else if is_held "lent" then
    let first = next_state state in
    let place, after = assignment first in
    (Ast.Lent_argument { place; at = (current_token first).position }, after)
  else if is_punct state "..." then
    let value, after = assignment (next_state state) in
    (Ast.Spread (value, current_position state), after)
  else
    let value, after = assignment state in
    (Ast.Single value, after)

and expression_list parser ~close ~what : Ast.js_element list * state = listed parser ~close ~what ~item:element_at

and element_at state : Ast.js_element * state =
  let spreads = is_punct state "..." in
  let value, after = assignment (if spreads then next_state state else state) in
  ((if spreads then Ast.Spread (value, current_position state) else Ast.Single value), after)

and listed : 'item. state -> close:string -> what:string -> item:(state -> 'item * state) -> 'item list * state =
 fun parser ~close ~what ~item ->
  let rec more state items =
    if is_punct state close then (List.rev items, next_state state)
    else begin
      if is_punct state "," then refuse_here state ("unsupported: holes in an array (`,,`), or a missing " ^ what);
      let element, after = item state in
      if is_punct after "," then more (next_state after) (element :: items)
      else if is_punct after close then more after (element :: items)
      else refuse_here after ("expected `,` or `" ^ close ^ "`, found " ^ token_text (current_token after).kind)
    end
  in
  more parser []

and expression parser : Ast.js_expression * state =
  let tree, after = assignment parser in
  if is_punct after "," then refuse_here after "unsupported: the comma operator" else (tree, after)

and primary parser : Ast.js_expression * state =
  or_fault (refuse_unsupported_word parser);
  let current = current_token parser in
  let site = current.position in
  let after = next_state parser in
  match current.kind with
  | Number (number, spelling) -> (Ast.Number (number, spelling, site), after)
  | Text text -> (Ast.Text text, after)
  | Template_whole text -> (Ast.Template ([ text ], [], []), after)
  | Template_head (text, substitution_place) -> template_rest after ~head:text ~substitution_place
  | Name "true" -> (Ast.Boolean true, after)
  | Name "false" -> (Ast.Boolean false, after)
  | Name "null" -> (Ast.Null, after)
  | Name "undefined" -> (Ast.Undefined, after)
  | Name "function" -> function_expression after site
  | Name text -> if is_reserved text then refuse_here parser ("`" ^ text ^ "` can't start an expression") else (Ast.Name (text, Unresolved, site), after)
  | Punct "(" ->
    let tree, after_tree = expression after in
    (tree, or_fault (expect_punct after_tree ")"))
  | Punct "[" ->
    let items, after_items = expression_list after ~close:"]" ~what:"item" in
    (Ast.Array_lit (items, site), after_items)
  | Punct "{" -> object_rest after site
  | Punct "/" -> refuse_here parser "unsupported: regular expressions"
  | Punct "#" -> or_fault (refusal_here parser Private_names)
  | Punct "@" -> refuse_here parser "unsupported: decorators"
  | other -> refuse_here parser ("expected an expression, found " ^ token_text other)

and function_declaration parser : Ast.js_statement * state =
  let site = current_position parser in
  let onward = next_state parser in
  let name, after_name =
    match function_name onward with
    | Some name, after -> (name, after)
    | None, _ -> refuse_here onward "a function declaration without a name"
  in
  let definition, after = function_rest after_name ~name:(Some name) ~position:site ~is_declared:true in
  (Ast.Function_declaration { definition = { definition with name }; slot = Unresolved }, after)

and function_expression parser site : Ast.js_expression * state =
  let name, after_name = function_name parser in
  let definition, after = function_rest after_name ~name ~position:site ~is_declared:false in
  match name with
  | None -> (Ast.Function definition, after)
  | Some name ->
    let desugared_site = { site with origin = Desugared } in
    let self : Ast.js_declarator =
      { pattern = Leaf (To_name (name, Unresolved, desugared_site)); written = None; init = Some (Plain_value (Function definition)); position = site }
    in
    let wrapper : Ast.js_function_definition =
      { name = None; parameters = { each = []; rest = None }; result = Ast.Unsaid; cost = None; contract = []; locals = [ name ]; base = Binding.unminted;
        statements = [ Ast.Declare (Self_name, [ self ]); Ast.Return (Ast.Name (name, Unresolved, desugared_site)) ];
        captures = true; position = desugared_site; number = after.next_number }
    in
    (Ast.Call { callee = Ast.Function wrapper; arguments = []; position = site; span = { start_offset = site.offset; end_offset = consumed_end after } }, { after with functions = after.functions + 1; next_number = after.next_number + 1 })

and function_name parser : string option * state =
  if is_punct parser "*" then or_fault (refusal_here parser Generators)
  else
    match (current_token parser).kind with
    | Name _ ->
      let name, after = or_fault (name_here parser "a function's name") in
      (Some name, after)
    | _ -> (None, parser)

and function_rest parser ~name ~position ~is_declared : Ast.js_function_definition * state =
  let parameters, after_list = parameter_list parser in
  let result, after_result = result_after after_list in
  let cost, contract, after_parameters = if is_declared then function_clauses after_result else (None, [], after_result) in
  function_body after_parameters ~name ~parameters ~result ~cost ~contract ~position ~functions_before:parser.functions

and function_clauses parser : Ast.js_claim option * Ast.js_contract_clause list * state =
  let rec read cost (newest_first : Ast.js_contract_clause list) state =
    let word : Ast.contract_word option = if is_word state "requires" then Some Requires else if is_word state "ensures" then Some Ensures else None in
    match word with
    | Some word ->
      let position = current_position state in
      let condition, after = clause_condition (next_state state) in
      read cost ({ word; condition; position } :: newest_first) after
    | None when is_word state "cost" -> (
      if cost <> None then or_fault (refusal_here state Shared_refusal.Function_costs_one);
      match claim_after state with
      | Some claim, after -> read (Some claim) newest_first after
      | None, _ -> (cost, List.rev newest_first, state))
    | None -> (cost, List.rev newest_first, state)
  in
  read None [] parser

and clause_condition parser : Ast.js_expression * state =
  let condition, after = expression parser in
  if after.functions > parser.functions then refuse_here parser "a clause can't hold a function";
  (condition, after)

and claim_after parser : Ast.js_claim option * state =
  let class_word : Ast.claim_class option =
    if not (is_word parser "cost") then None else match (next_token parser).kind with Name word -> Ast.claim_class_named word | _ -> None
  in
  let position = current_position parser in
  match class_word with
  | None -> (None, parser)
  | Some Constant_class -> (Some { over = Constant; position }, next_state (next_state parser))
  | Some (Sized sized_class) ->
    let size, closed = parenthesized (next_state (next_state parser)) in
    (Some { over = Over { sized_class; size }; position }, closed)

and loop_clauses parser : Ast.js_loop_clauses * state =
  let rec read (clauses : Ast.js_loop_clauses) state =
    let current = current_token state and next = next_token state in
    if Parser_basics.is_invariant_head current next then begin
      let position = current_position state in
      let condition, after = clause_condition (next_state state) in
      read { clauses with invariants = Long_lists.append clauses.invariants [ { condition; position } ] } after
    end
    else if Parser_basics.is_cost_head current next then begin
      if clauses.cost <> None then or_fault (refusal_here state Shared_refusal.Loop_costs_one);
      match claim_after state with
      | Some claim, after -> read { clauses with cost = Some claim } after
      | None, _ -> (clauses, state)
    end
    else (clauses, state)
  in
  read { cost = None; invariants = [] } parser

and object_rest parser site : Ast.js_expression * state =
  let rec more state parts =
    if is_punct state "}" then (Ast.Object_lit (List.rev parts, site), next_state state)
    else
      let part, after =
        if is_punct state "..." then
          let value, after = assignment (next_state state) in
          (Ast.Object_spread (value, current_position state), after)
        else
          let field, after = property state in
          (Ast.Field field, after)
      in
      more (or_fault (after_part after "}" "an object")) (part :: parts)
  in
  more parser []

and property parser : Ast.js_property * state =
  let current = current_token parser in
  let site = current.position in
  let next = (next_token parser).kind in
  let key =
    match current.kind with
    | Name (("get" | "set" | "async") as text) ->
      if next <> Punct ":" && next <> Punct "(" && next <> Punct "," && next <> Punct "}" then or_fault (refusal_here parser Accessors) else text
    | Name text | Text text -> text
    | Number (number, _) -> Number_text.number_text number
    | Punct "[" -> or_fault (refusal_here parser Computed_names)
    | Punct "*" -> or_fault (refusal_here parser Generators)
    | other -> refuse_here parser ("expected a property's name, found " ^ token_text other)
  in
  if key = "__proto__" && next = Punct ":" then refuse_here parser "unsupported: `__proto__:` in an object literal, which sets the object's prototype";
  let after_key = next_state parser in
  if is_punct after_key ":" then
    let value, after = assignment (next_state after_key) in
    ({ key = key; value = with_name_given value key }, after)
  else if is_punct after_key "(" then
    let parameters, after_list = parameter_list after_key in
    let result, after_parameters = result_after after_list in
    let definition, after = function_body after_parameters ~name:(Some key) ~parameters ~result ~cost:None ~contract:[] ~position:site ~functions_before:after_key.functions in
    ({ key = key; value = Ast.Function definition }, after)
  else
    match current.kind with
    | Name text ->
      if is_reserved text then refuse_here parser ("`" ^ text ^ "` is a reserved word, not a name")
      else ({ key = text; value = Ast.Name (text, Unresolved, site) }, after_key)
    | _ -> or_fault (refusal_here after_key Colon_expected)

and template_rest parser ~head ~substitution_place : Ast.js_expression * state =
  let rec more state ~texts ~parts ~places =
    let part, after = expression state in
    let closing = current_token after in
    match closing.kind with
    | Template_middle (text, next_substitution_place) -> more (next_state after) ~texts:(text :: texts) ~parts:(part :: parts) ~places:(next_substitution_place :: places)
    | Template_tail text ->
      let in_order items = List.rev items in
      (Ast.Template (in_order (text :: texts), in_order (part :: parts), in_order places), next_state after)
    | other -> refuse_here after ("expected `}` to close a template's `${`, found " ^ token_text other)
  in
  more parser ~texts:[ head ] ~parts:[] ~places:[ substitution_place ]

and pattern parser mode : Ast.js_pattern * state =
  if is_punct parser "[" then nested (next_state parser) (fun inside -> array_pattern inside mode)
  else if is_punct parser "{" then nested (next_state parser) (fun inside -> object_pattern inside mode)
  else
    let site = current_position parser in
    match mode with
    | Declaring ->
      let name, after = or_fault (name_here parser "a name to declare") in
      (Ast.Leaf (To_name (name, Unresolved, site)), after)
    | Assigning ->
      let tree, after = call_or_member parser in
      (Ast.Leaf (assignment_target tree site), after)

and array_pattern parser mode : Ast.js_pattern * state =
  let rec more state items ~rest =
    if is_punct state "]" then (Ast.Array_pattern (List.rev items, rest), next_state state)
    else if is_punct state "," then more (next_state state) (Ast.Hole :: items) ~rest
    else if is_punct state "..." then begin
      let bound, after = pattern (next_state state) mode in
      if not (is_punct after "]") then refuse_here after "SyntaxError: Rest element must be last element";
      more after items ~rest:(Some bound)
    end
    else
      let bound, after_pattern = pattern state mode in
      let default, after_default = default_after after_pattern bound in
      more (or_fault (after_part after_default "]" "an array pattern")) (Ast.Item { pattern = bound; default } :: items) ~rest
  in
  more parser [] ~rest:None

and object_pattern parser mode : Ast.js_pattern * state =
  let rec more state properties ~rest =
    if is_punct state "}" then (Ast.Object_pattern (List.rev properties, rest), next_state state)
    else if is_punct state "..." then begin
      let bound, after = pattern (next_state state) mode in
      if not (is_leaf bound) then
        refuse_here (next_state state) "SyntaxError: `...` must be followed by an assignable reference in assignment contexts";
      if not (is_punct after "}") then refuse_here after "SyntaxError: Rest element must be last element";
      more after properties ~rest:(Some bound)
    end
    else begin
      let current = current_token state in
      let site = current.position in
      let key =
        match current.kind with
        | Name text | Text text -> text
        | Number (number, _) -> Number_text.number_text number
        | Punct "[" -> or_fault (refusal_here state Computed_names)
        | other -> refuse_here state ("expected a property's name, found " ^ token_text other)
      in
      let after_key = next_state state in
      let bound, after_pattern =
        if is_punct after_key ":" then pattern (next_state after_key) mode
        else
          match current.kind with
          | Name text when not (is_reserved text) -> (Ast.Leaf (To_name (text, Unresolved, site)), after_key)
          | _ -> or_fault (refusal_here after_key Colon_expected)
      in
      let default, after_default = default_after after_pattern bound in
      let property : Ast.js_property_pattern = { key = key; value = { pattern = bound; default } } in
      more (or_fault (after_part after_default "}" "an object pattern")) (property :: properties) ~rest
    end
  in
  more parser [] ~rest:None

and declaration parser binding : Ast.js_statement * state =
  let declared, after = declarators (next_state parser) binding in
  (Ast.Declare (binding, declared), or_fault (end_of_statement after))

and owned_declaration parser : Ast.js_statement * state =
  let binding = if is_word parser "const" then Ast.Const else Ast.Let in
  let named = next_state parser in
  (match (current_token named).kind with Name word when not (is_reserved word) -> () | _ -> refuse_here named (Shared_refusal.refusal_text Owned_declares_name));
  let declared, after = declarators named binding in
  match declared with
  | [ { pattern = Leaf (To_name (name, slot, position)); written; init; _ } ] ->
    (Ast.Declare_owned { binding; name; slot; position; written; value = init }, or_fault (end_of_statement after))
  | [ _ ] -> refuse_here named (Shared_refusal.refusal_text Owned_declares_name)
  | _ -> refuse_here named (Shared_refusal.refusal_text Owned_declares_one)

and declarators parser binding : Ast.js_declarator list * state =
  let rec more parser declared =
    let site = current_position parser in
    let bound, after_bound = pattern parser Declaring in
    let written, after_pattern = written_after after_bound in
    let declarator, after =
      if is_punct after_pattern "=" then
        let value, after = assigned_value (next_state after_pattern) in
        ({ Ast.pattern = bound; written; init = Some (named_value value bound); position = site }, after)
      else if not (is_leaf bound) then refuse_here after_pattern "SyntaxError: Missing initializer in destructuring declaration"
      else if binding = Ast.Const then refuse_here after_pattern "a `const` without a value"
      else ({ Ast.pattern = bound; written; init = None; position = site }, after_pattern)
    in
    let declared = declarator :: declared in
    if is_punct after "," then more (next_state after) declared else (List.rev declared, after)
  in
  more parser []

and if_statement parser : Ast.js_statement * state =
  let test, closed = parenthesized (next_state parser) in
  let yes, after_yes = body_statement closed in
  if is_word after_yes "else" then
    let no, after = body_statement (next_state after_yes) in
    (Ast.If (test, yes, no), after)
  else (Ast.If (test, yes, Ast.Empty), after_yes)

and labelled_statement parser name : Ast.js_statement * state =
  if List.mem (Loop_label name) parser.enclosing || List.mem (Block_label name) parser.enclosing then
    refuse_here parser ("SyntaxError: Label '" ^ name ^ "' has already been declared");
  let after_colon = next_state (next_state parser) in
  let enclosure = if is_loop_start after_colon then Loop_label name else Block_label name in
  let number = List.length (label_names parser.enclosing) in
  let body, after = body_statement (state_inside after_colon enclosure) in
  let labelled =
    match body with
    | Ast.While loop -> Ast.While { loop with labels = Long_lists.append loop.labels [ number ] }
    | Ast.For loop -> Ast.For { loop with labels = Long_lists.append loop.labels [ number ] }
    | Ast.For_of loop -> Ast.For_of { loop with labels = Long_lists.append loop.labels [ number ] }
    | other -> Ast.Labelled (number, other)
  in
  (labelled, state_outside ~inner:after ~outer:parser)

and loop_statement parser : Ast.js_statement * state =
  let functions_before = parser.functions in
  let onward = or_fault (expect_punct (next_state parser) "(") in
  let binding = if is_word onward "let" then Some Ast.Let else if is_word onward "const" then Some Ast.Const else None in
  let past_binding = after_binding (next_state onward) in
  match binding with
  | Some binding when is_word past_binding "of" -> iteration_rest (next_state onward) binding
  | Some _ when is_word past_binding "in" -> refuse_here onward "unsupported: `for ... in` (use `for ... of` over Object.keys)"
  | _ ->
    let init, after_init =
      match binding with
      | Some binding ->
        let declared, after = declarators (next_state onward) binding in
        (Ast.Declare (binding, declared), after)
      | None when is_punct onward ";" -> (Ast.Empty, onward)
      | None ->
        let value, after = expression onward in
        (Ast.js_statement_made value, after)
    in
    let past_init = or_fault (expect_punct after_init ";") in
    let test, after_test =
      if is_punct past_init ";" then (None, past_init)
      else
        let value, after = expression past_init in
        (Some value, after)
    in
    let past_test = or_fault (expect_punct after_test ";") in
    let update, after_update =
      if is_punct past_test ")" then (None, past_test)
      else
        let value, after = expression past_test in
        (Some (Ast.js_update_made value), after)
    in
    let closed = or_fault (expect_punct after_update ")") in
    let clauses, after_clauses = loop_clauses closed in
    let body, after_body = body_statement (state_inside after_clauses Looping) in
    let after = state_outside ~inner:after_body ~outer:closed in
    let names = or_fault (Scope_layout.scope_names [] ([ init ])) in
    let loop : Ast.js_for_loop =
      { labels = []; names = names; base = Binding.unminted; init = init; test = test; update = update; clauses; body = body;
        captures = capture_since after functions_before }
    in
    (Ast.For loop, after)

and iteration_rest parser binding : Ast.js_statement * state =
  let site = current_position parser in
  let bound, after_bound = pattern parser Declaring in
  let written, after_pattern = written_after after_bound in
  let names = Ast.pattern_names bound in
  Option.iter (fun name -> raise (Fault (Scope_layout.redeclaration site name))) (Scope_layout.repeated_name names);
  let iterable, after_iterable = assignment (next_state after_pattern) in
  let closed = or_fault (expect_punct after_iterable ")") in
  let functions_before = closed.functions in
  let clauses, after_clauses = loop_clauses closed in
  let body, after_body = body_statement (state_inside after_clauses Looping) in
  let after = state_outside ~inner:after_body ~outer:closed in
  let capture = after_pattern.functions > parser.functions || capture_since after functions_before in
  let loop : Ast.js_for_of_loop =
    { labels = []; binding = binding; pattern = bound; written; names = names; base = Binding.unminted; iterable = iterable;
      clauses; body = body; captures = capture; position = site }
  in
  (Ast.For_of loop, after)

and switch_statement parser : Ast.js_statement * state =
  let functions_before = parser.functions in
  let discriminant, closed = parenthesized (next_state parser) in
  let opened = state_inside (or_fault (expect_punct closed "{")) Switching in
  let case_ends state = is_punct state "}" || is_word state "case" || is_word state "default" in
  let rec more state ~seen_default cases =
    if is_punct state "}" then (List.rev cases, state)
    else
      let test, after_test =
        if is_word state "case" then
          let value, after = expression (next_state state) in
          (Some value, or_fault (expect_punct after ":"))
        else if is_word state "default" then begin
          if seen_default then refuse_here state "SyntaxError: More than one default clause in switch statement";
          (None, or_fault (expect_punct (next_state state) ":"))
        end
        else refuse_here state ("expected `case`, `default` or `}` in a `switch`, found " ^ token_text (current_token state).kind)
      in
      let statements, after = statements_until after_test ~closes:case_ends ~unended:"a `switch` that never ends (expected `}`)" in
      let case : Ast.js_case = { test = test; statements = statements } in
      let is_default : bool = Option.is_none test in
      more after ~seen_default:(seen_default || is_default) (case :: cases)
  in
  let cases, closing = more opened ~seen_default:false [] in
  let statements = List.concat_map (fun (case : Ast.js_case) -> case.statements) cases in
  let scope = Option.map Ast.parsed_scope (or_fault (Scope_layout.statements_scope statements)) in
  let switched : Ast.js_switch_statement =
    { discriminant = discriminant; cases = cases; scope; captures = capture_since closing functions_before }
  in
  (Ast.Switch switched, state_outside ~inner:(next_state closing) ~outer:parser)

type parsed_program = { tree : Ast.js_written_program; function_count : int }

let is_expect_start parser : bool =
  is_word parser "expect"
  &&
  match (next_token parser).kind with
  | Name word when is_infix_word word -> false
  | Name _ | Number _ | Text _ | Template_whole _ | Template_head _ | Punct ("!" | "~" | "(" | "[" | "-") -> true
  | _ -> false

let expect_item parser : Ast.js_item * state =
  let keyword = current_token parser in
  let condition, after = expression (next_state parser) in
  if not (is_punct after ";") then refuse_here after "expected `;` after an `expect`";
  let span : Ast.span = { start_offset = keyword.position.offset; end_offset = (current_token after).end_offset } in
  (Ast.Expect { condition; position = keyword.position; span }, next_state after)

let alias_item parser : Ast.js_item * state =
  let keyword = current_token parser in
  let name = alias_name parser in
  match Written_type.read_alias parser.tokens (parser.token_index + 3) ~name with
  | Error fault -> written_fault parser fault
  | Ok reading ->
    let after = { parser with token_index = reading.next } in
    if not (is_punct after ";") then refuse_here after (Shared_refusal.refusal_text (Alias_unended name));
    (Ast.Type_alias { name; body = reading.read; position = keyword.position }, next_state after)

let program parser : parsed_program =
  let rec more parser items =
    if is_end parser then (List.rev items, parser)
    else if is_expect_start parser then
      let each, after = expect_item parser in
      more after (each :: items)
    else if is_alias_start parser then
      let each, after = alias_item parser in
      more after (each :: items)
    else
      let each, after = statement parser in
      more after (Ast.Statement each :: items)
  in
  let items, ended = more parser [] in
  let written : Ast.js_written_program = { items; scope = None; captures = capture_since ended 0 } in
  let names = or_fault (Scope_layout.scope_names [] (Ast.statements_without_expects written)) in
  { tree = { written with scope = Some (Ast.parsed_scope names) }; function_count = ended.next_number }

let parsed_program text : (parsed_program, Lexer.fault) result =
  let* tokens = Lexer.tokens text in
  match program (start tokens) with parsed -> Ok parsed | exception Fault fault -> Error fault

let unresolved_program text : (Ast.js_written_program, Lexer.fault) result = Result.map (fun (parsed : parsed_program) -> parsed.tree) (parsed_program text)
