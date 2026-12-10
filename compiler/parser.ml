(* Cut over from the transpiler's output for js/roc/Parser.roc at commit
   18dec86; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). The suspicion markers are where improvement starts. *)

(* Recursive descent, one function per statement form and per precedence
   level. A parse step takes the state at its first token and gives its
   value and the state after it, as a pair.

   Faults: a parse that fails raises [Fault] where it fails, and the one
   entry, [unresolved_program_of], catches it and returns the fault as its
   result. Nothing outside this module sees the exception: parser.mli does
   not export it, and no other module raises or catches it. The modules the
   parser calls (ParserBasics, ScopeLayout, ClassDesugaring) return their
   faults as results, which [or_fault] raises. *)

open Roc
open Try_syntax
open Parser_basics

exception Fault of Lexer.fault

(* A result's value, or its fault raised. *)
let or_fault = function Ok value -> value | Error fault -> raise (Fault fault)

(* A fault at the current token. *)
let refuse_here parser why = raise (Fault (fault_here parser why))

(* A step still written with results and a Parsed record (the expressions,
   the functions and the classes, until their slices of the rewrite), as a
   pair. Removed when the last of them is rewritten. *)
let bridged parsed =
  let { parser; value } = or_fault parsed in
  (value, parser)

type jump = Breaking | Continuing

type pattern_mode = Declaring | Assigning

type naming = Declared | Expressed

(* A function's parameters: their names in order, and how they bind. *)
type parameters = { names : string Rlist.t; binding : Ast.parameter_binding }

(* An operator a binary level reads: its spelling and its tree. *)
type operator_spelling = { punct : string; operator : Ast.binary_operator }

(* A `for` loop's head: `let` or `const`, or neither. *)
type loop_binding = Bound of Ast.binding | Unbound

(* A `break` or `continue`'s label, as written. *)
type label_name = Named of string | Unlabelled

(* Whether a `break` or `continue` may jump where it stands. *)
type jump_verdict = Allowed | Refused of string

(* What a unary expression starts with: an operator, `++` or `--`, or neither. *)
type unary_prefix = No_operator | Operator of Ast.unary_operator | Prefixed of Ast.step

(* The assignment operator [kind] spells, if it spells one. *)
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

(* One left-associative level of binary operators: [operand] parses each
   side, and [operators] are the level's spellings. *)
let binary_level parser (operators : operator_spelling list) operand : Ast.expression * state =
  let rec more built state =
    let current = current_token state in
    match List.find_opt (fun spelled -> current.kind = Punct spelled.punct) operators with
    | Some spelled ->
      let right, after = operand (next_state state) in
      more (Ast.Binary (spelled.operator, built, right, position_of_token current)) after
    | None -> (built, state)
  in
  let first, after = operand parser in
  more first after

(* An operand of `**`, from [start], its first token: a number literal
   (negated or in parentheses or not) that is whole but spelled with a
   decimal point or an exponent is refused, so a whole power is always
   spelled as an integer. *)
let operand_spelled ~start ~operand =
  let is_literal = match (operand : Ast.expression) with Number _ | Unary (Negate, Number _, _) -> true | _ -> false in
  let rec past_signs state = if is_punct state "(" || is_punct state "-" then past_signs (next_state state) else state in
  let state = past_signs start in
  match (current_token state).kind with
  | Number (number, Decimal) when is_literal && Float.floor number = number ->
    refuse_here state ("`**` takes a whole number spelled as an integer: write `" ^ Number_text.text_for number ^ "`, with no decimal point or exponent")
  | _ -> ()

(* The target an assignment's left side names; anything else is refused at
   [position], the left side's start. *)
let target_of (tree : Ast.expression) position : Ast.target =
  let refuse why = raise (Fault (fault_at position why)) in
  match tree with
  | Name (text, slot, name_position) -> To_name (text, slot, name_position)
  | Member (receiver, key, _) -> To_member (receiver, key)
  | Index (receiver, key, _) -> To_index (receiver, key)
  | Array_lit _ | Object_lit _ -> refuse "unsupported: destructuring"
  | Chain _ -> refuse "SyntaxError: Invalid left-hand side in assignment"
  | _ -> refuse "this can't be assigned to"

(* [tree] as an assignment's or an update's target, at [position]: never
   `this`, a class's name or a class's static method. *)
let target_here parser ~tree ~position : Ast.target =
  let target = target_of tree position in
  let refuse why = raise (Fault (fault_at position why)) in
  match target with
  | To_name (text, _, _) ->
    if text = "this" then refuse "SyntaxError: Invalid left-hand side in assignment"
    else if Rlist.contains ~eq:String.equal parser.class_names text then refuse (Class_desugaring.class_refusal (Assigns_class text))
    else if String.contains text '.' then refuse (Class_desugaring.class_refusal Assigns_static)
    else target
  | To_member _ | To_index _ -> target

(* The function count a class declaration adds, as the Roc counts it. *)
let desugared_functions = 2

(* `break` or `continue`, with its label if one follows on the same line. *)
let jump parser jumping : Ast.statement * state =
  let onward = next_state parser in
  let found = current_token onward in
  let label, after =
    match found.kind with
    | Name text when found.before = Same_line && not (is_reserved text) -> (Named text, next_state onward)
    | _ -> (Unlabelled, onward)
  in
  let encloses enclosure = Rlist.contains ~eq:( = ) parser.enclosing enclosure in
  let verdict =
    match (jumping, label) with
    | Breaking, Unlabelled when (not (encloses Looping)) && not (encloses Switching) -> Refused "SyntaxError: Illegal break statement"
    | Continuing, Unlabelled when not (encloses Looping) -> Refused "SyntaxError: Illegal continue statement: no surrounding iteration statement"
    | Continuing, Named name when encloses (Block_label name) ->
      Refused ("SyntaxError: Illegal continue statement: '" ^ name ^ "' does not denote an iteration statement")
    | _, Named name when (not (encloses (Loop_label name))) && not (encloses (Block_label name)) -> Refused ("SyntaxError: Undefined label '" ^ name ^ "'")
    | _ -> Allowed
  in
  match verdict with
  | Refused why -> refuse_here parser why
  | Allowed ->
    let ended = or_fault (end_of_statement after) in
    let numbered = match label with Unlabelled -> Ast.Unlabelled | Named name -> Ast.Named (label_number parser.enclosing name) in
    let jumped = match jumping with Breaking -> Ast.Break numbered | Continuing -> Ast.Continue numbered in
    (jumped, ended)

(* One statement, chosen by its first token. A dispatcher, long because the
   statement forms are many; each form with more than a few steps has its
   own function. *)
let rec statement parser : Ast.statement * state =
  if is_word parser "class" then class_declaration parser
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
    | Name "function" ->
      let definition, after = function_rest (next_state parser) (position_of_token current) Declared in
      (Ast.Function_declaration (definition, Ast.Unresolved), after)
    | Name "if" -> if_statement parser
    | Name "while" ->
      let test, closed = parenthesized (next_state parser) in
      let body, after = body_statement (state_inside closed Looping) in
      (Ast.While { while_test = test; while_body = body; while_order = Test_first; while_labels = Rlist.empty }, state_outside ~inner:after ~outer:parser)
    | Name "do" ->
      let body, after_body = body_statement (state_inside (next_state parser) Looping) in
      if not (is_word after_body "while") then refuse_here after_body "expected `while` after a `do` loop's body";
      let test, closed = parenthesized (next_state (state_outside ~inner:after_body ~outer:parser)) in
      let ended = if is_punct closed ";" then next_state closed else closed in
      (Ast.While { while_test = test; while_body = body; while_order = Test_after; while_labels = Rlist.empty }, ended)
    | Name text when (next_token parser).kind = Punct ":" && not (is_reserved text) -> labelled_statement parser text
    | Name "for" -> loop_statement parser
    | Name "return" ->
      let onward = next_state parser in
      let next = current_token onward in
      if is_punct onward ";" || is_punct onward "}" || next.kind = End || next.before = New_line then (Ast.Return Ast.Undefined, or_fault (end_of_statement onward))
      else
        let value, after = expression onward in
        (Ast.Return value, or_fault (end_of_statement after))
    | Name "try" -> try_statement parser
    | Name "switch" -> switch_statement parser
    | Name "throw" ->
      let onward = next_state parser in
      if (current_token onward).before = New_line then refuse_here onward "SyntaxError: Illegal newline after throw";
      let value, after = expression onward in
      (Ast.Throw (value, position_of_token current), or_fault (end_of_statement after))
    | Name "break" -> jump parser Breaking
    | Name "continue" -> jump parser Continuing
    | _ ->
      let value, after = expression parser in
      (Ast.Expression value, or_fault (end_of_statement after))
  end

(* Statements up to the first token [closes] accepts, which is left; the
   end of the program before it is refused with [unended]. *)
and statements_until parser ~closes ~unended : Ast.statement Rlist.t * state =
  let rec more parser listed =
    if closes parser then (Rlist.of_list (List.rev listed), parser)
    else if is_end parser then refuse_here parser unended
    else
      let each, after = statement parser in
      more after (each :: listed)
  in
  more parser []

and block parser : Ast.block * state =
  let functions_before = parser.functions in
  let opened = or_fault (expect_punct parser "{") in
  let statements, closing = statements_until opened ~closes:(fun state -> is_punct state "}") ~unended:"a block that never ends (expected `}`)" in
  let scoping = or_fault (Scope_layout.scoping_of statements) in
  ({ block_statements = statements; block_scoping = scoping; block_capture = capture_since closing functions_before }, next_state closing)

(* The body of `if`, `while` or `for`: one statement, not a declaration. *)
and body_statement parser : Ast.statement * state =
  if is_word parser "let" || is_word parser "const" || is_word parser "class" then
    refuse_here parser "SyntaxError: Lexical declaration cannot appear in a single-statement context"
  else if is_word parser "function" then
    refuse_here parser "unsupported: a function declared as the lone body of `if`, `while` or `for` (put it in a block)"
  else statement parser

(* `(test)`, as `if`, `while`, `do` and `switch` write it. *)
and parenthesized parser : Ast.expression * state =
  let opened = or_fault (expect_punct parser "(") in
  let test, after = expression opened in
  (test, or_fault (expect_punct after ")"))

(* A class declaration, desugared (ClassDesugaring) into `let` declarators. *)
and class_declaration parser : Ast.statement * state =
  let site = current_position parser in
  let named = next_state parser in
  let name =
    match (current_token named).kind with
    | Name text when not (is_reserved text) -> text
    | other -> refuse_here named ("expected a class's name, found " ^ token_text other)
  in
  let parent, after_heading = bridged (Class_desugaring.class_parent (next_state named)) in
  let opened = or_fault (expect_punct after_heading "{") in
  let body, after_body = class_body opened parent in
  let desugared = Class_desugaring.class_desugared ~name ~parent ~body ~at:site in
  let after =
    { after_body with functions = after_body.functions + desugared_functions; classes = Rlist.append after_body.classes desugared.parsed_class }
  in
  (Ast.Declare (Ast.Let, desugared.declarators), after)

(* A class's members up to its `}`: the constructor, the methods and the
   static methods, each parsed as a function with its receiver. *)
and class_body parser parent : Class_desugaring.class_body * state =
  let rec more state ~constructor ~methods ~statics ~supers =
    if is_punct state "}" then
      let body : Class_desugaring.class_body =
        { constructor; methods = Rlist.of_list (List.rev methods); statics = Rlist.of_list (List.rev statics); supers }
      in
      (body, next_state state)
    else if is_end state then or_fault (Class_desugaring.class_refused state Never_ends)
    else if is_punct state ";" then more (next_state state) ~constructor ~methods ~statics ~supers
    else begin
      let is_static = is_word state "static" && (next_token state).kind <> Punct "(" in
      let key_at = if is_static then next_state state else state in
      let key = or_fault (Class_desugaring.method_key key_at) in
      let refuse refusal = or_fault (Class_desugaring.class_refused key_at refusal) in
      let code : class_code = { parent; this_uses = 0; super_calls = 0; supers = Rlist.empty } in
      let receiver = if is_static then In_static else if key = "constructor" then Constructing code else In_method code in
      let after_key = next_state key_at in
      let parameters, after_parameters = parameter_list { after_key with receiver } in
      let written, after_member =
        function_body after_parameters ~name:key ~parameters ~position:(current_position key_at) ~functions_before:after_key.functions
      in
      let state = { after_member with receiver = parser.receiver } in
      match after_member.receiver with
      | Constructing made ->
        (match constructor with Class_desugaring.Written _ -> refuse Two_constructors | Class_desugaring.Default -> ());
        or_fault (Class_desugaring.constructor_checked ~definition:written ~made ~refused_at:key_at);
        more state ~constructor:(Class_desugaring.Written written) ~methods ~statics ~supers
      | In_method made -> more state ~constructor ~methods:(written :: methods) ~statics ~supers:(Rlist.concat supers made.supers)
      | In_static ->
        if List.exists (fun (each : Ast.function_definition) -> each.function_name = key) statics then refuse (Two_statics key);
        more state ~constructor ~methods ~statics:(written :: statics) ~supers
      | No_receiver -> Crash.crash "Parser.class_body: a member has its class's receiver"
    end
  in
  more parser ~constructor:Class_desugaring.Default ~methods:[] ~statics:[] ~supers:Rlist.empty

(* A function's body after its parameters: its block, parsed with none of
   the enclosing code's labels or loops, and its names. *)
and function_body parser ~name ~parameters ~position ~functions_before : Ast.function_definition * state =
  let body, after = block { parser with enclosing = Rlist.empty } in
  let names = or_fault (Scope_layout.scope_names parameters.names body.block_statements) in
  let definition : Ast.function_definition =
    { function_name = name; function_parameters = parameters.names; function_binding = parameters.binding; function_names = names;
      function_statements = body.block_statements; function_capture = capture_since after functions_before; function_form = Ordinary;
      function_position = position }
  in
  (definition, { after with functions = after.functions + 1; enclosing = parser.enclosing })

(* `(a, [b, c] = d, ...rest)`: the names in order, each once, and the
   binding, Plain when every parameter is a name with no default. *)
and parameter_list parser : parameters * state =
  let rec more state ~names ~items ~rest ~plain =
    if is_punct state ")" then
      let binding = if plain then Ast.Plain else Ast.Patterned { items = Rlist.of_list (List.rev items); rest } in
      ({ names; binding }, next_state state)
    else begin
      let rests = is_punct state "..." in
      let bound, after_pattern = pattern (if rests then next_state state else state) Declaring in
      let add names name =
        if Rlist.contains ~eq:String.equal names name then refuse_here state ("unsupported: two parameters named `" ^ name ^ "`")
        else Rlist.append names name
      in
      let names = Rlist.fold_left add names (Ast.pattern_names bound) in
      if rests then begin
        if not (is_punct after_pattern ")") then refuse_here after_pattern "SyntaxError: Rest parameter must be last formal parameter";
        more after_pattern ~names ~items ~rest:(Ast.Rest_of bound) ~plain:false
      end
      else
        let default, after_default = default_after after_pattern bound in
        let plain = plain && match (bound, default) with Leaf _, No_default -> true | _ -> false in
        let item : Ast.parameter = { parameter_pattern = bound; parameter_default = default } in
        more (or_fault (after_part after_default ")" "the parameters")) ~names ~items:(item :: items) ~rest ~plain
    end
  in
  more (or_fault (expect_punct parser "(")) ~names:Rlist.empty ~items:[] ~rest:Ast.No_rest ~plain:true

(* `= value` after a pattern, or no default. *)
and default_after parser bound : Ast.default * state =
  if is_punct parser "=" then
    let value, after = assignment (next_state parser) in
    (Ast.Defaulted (Scope_layout.named_for value bound), after)
  else (Ast.No_default, parser)

(* An arrow function; a pattern assigned (`[a, b] = c`); or a conditional,
   with an assignment operator and its value after it or not. *)
and assignment parser : Ast.expression * state =
  if is_arrow_start parser then arrow parser
  else if is_pattern_assignment parser then begin
    let site = current_position parser in
    let bound, after_pattern = pattern parser Assigning in
    let onward = or_fault (expect_punct after_pattern "=") in
    let value, after = assignment onward in
    (Ast.Destructure (bound, value, site), after)
  end
  else
    let site = current_position parser in
    let left, after_left = conditional parser in
    match assignment_operator (current_token after_left).kind with
    | None -> (left, after_left)
    | Some operator ->
      let target = target_here after_left ~tree:left ~position:site in
      let value, after = assignment (next_state after_left) in
      let value = match target with To_name (text, _, _) -> Scope_layout.with_name_given value text | To_member _ | To_index _ -> value in
      (Ast.Assign (target, operator, value, site), after)

(* `x => body` or `(parameters) => body`, the body a block or an expression. *)
and arrow parser : Ast.expression * state =
  let site = current_position parser in
  let functions_before = parser.functions in
  let parameters, after_parameters =
    match (current_token parser).kind with
    | Name _ ->
      let name, after = bridged (name_here parser "a parameter's name") in
      ({ names = Rlist.of_list [ name ]; binding = Ast.Plain }, after)
    | _ -> parameter_list parser
  in
  let onward = or_fault (expect_punct after_parameters "=>") in
  if is_punct onward "{" then
    let definition, after = function_body onward ~name:"" ~parameters ~position:site ~functions_before in
    (Ast.Function definition, after)
  else
    let value, after = assignment onward in
    let definition : Ast.function_definition =
      { function_name = ""; function_parameters = parameters.names; function_binding = parameters.binding; function_names = parameters.names;
        function_statements = Rlist.of_list [ Ast.Return value ]; function_capture = capture_since after functions_before; function_form = Ordinary;
        function_position = site }
    in
    (Ast.Function definition, { after with functions = after.functions + 1 })

and conditional parser : Ast.expression * state =
  let test, after_test = logical_or parser in
  if is_punct after_test "?" then
    let yes, after_yes = assignment (next_state after_test) in
    let onward = or_fault (expect_punct after_yes ":") in
    let no, after = assignment onward in
    (Ast.Conditional (test, yes, no), after)
  else (test, after_test)

and logical_or parser : Ast.expression * state =
  let rec more built state =
    let operator = if is_punct state "||" then Some Ast.Or else if is_punct state "??" then Some Ast.Nullish else None in
    match operator with
    | Some operator ->
      let right, after = logical_and (next_state state) in
      more (Ast.Logical (operator, built, right)) after
    | None -> (built, state)
  in
  let first, after = logical_and parser in
  more first after

and logical_and parser : Ast.expression * state =
  let rec more built state =
    if is_punct state "&&" then
      let right, after = bitwise_or (next_state state) in
      more (Ast.Logical (Ast.And, built, right)) after
    else (built, state)
  in
  let first, after = bitwise_or parser in
  more first after

and bitwise_or parser = binary_level parser [ { punct = "|"; operator = Bit_or } ] bitwise_exclusive_or

and bitwise_exclusive_or parser = binary_level parser [ { punct = "^"; operator = Bit_exclusive_or } ] bitwise_and

and bitwise_and parser = binary_level parser [ { punct = "&"; operator = Bit_and } ] equality

and equality parser : Ast.expression * state =
  let tree, after = binary_level parser [ { punct = "==="; operator = Strict_equal }; { punct = "!=="; operator = Strict_not_equal } ] relational in
  or_fault (refuse_operator after (Rlist.of_list [ "=="; "!=" ]) "unsupported: loose equality, use `===` or `!==`");
  (tree, after)

and relational parser : Ast.expression * state =
  let operators =
    [ { punct = "<"; operator = Ast.Less }; { punct = "<="; operator = Less_or_equal }; { punct = ">"; operator = Greater }; { punct = ">="; operator = Greater_or_equal } ]
  in
  let tree, after = binary_level parser operators shift in
  if is_word after "in" then refuse_here after "unsupported: `in`"
  else if is_word after "instanceof" then begin
    let site = current_position after in
    let class_at = next_state after in
    match (current_token class_at).kind with
    | Name name when Rlist.contains ~eq:String.equal class_at.class_names name ->
      (Ast.Instance_of (tree, Ast.Name (name, Unresolved, current_position class_at), name, site), next_state class_at)
    | _ -> or_fault (Class_desugaring.class_refused after Instanceof_other)
  end
  else (tree, after)

and shift parser =
  binary_level parser [ { punct = "<<"; operator = Shift_left }; { punct = ">>"; operator = Shift_right }; { punct = ">>>"; operator = Shift_right_unsigned } ] additive

and additive parser = binary_level parser [ { punct = "+"; operator = Add }; { punct = "-"; operator = Subtract } ] multiplicative

and multiplicative parser =
  binary_level parser [ { punct = "*"; operator = Multiply }; { punct = "/"; operator = Divide }; { punct = "%"; operator = Remainder } ] exponent

(* `**`, right-associative, its operands' spelling checked. *)
and exponent parser : Ast.expression * state =
  let base, after_base = unary parser in
  if is_punct after_base "**" then begin
    let site = current_position after_base in
    let raised = next_state after_base in
    let power, after = exponent raised in
    operand_spelled ~start:parser ~operand:base;
    operand_spelled ~start:raised ~operand:power;
    (Ast.Binary (Power, base, power, site), after)
  end
  else (base, after_base)

and unary parser : Ast.expression * state =
  let site = current_position parser in
  let prefix =
    match (current_token parser).kind with
    | Punct "!" -> Operator Not
    | Punct "-" -> Operator Negate
    | Punct "+" -> Operator Plus
    | Name "typeof" -> Operator Type_of
    | Punct "++" -> Prefixed Increment
    | Punct "--" -> Prefixed Decrement
    | Punct "~" -> Operator Bit_not
    | _ -> No_operator
  in
  match prefix with
  | Operator operator ->
    let operand, after = unary (next_state parser) in
    (Ast.Unary (operator, operand, site), after)
  | Prefixed step ->
    let operand, after = unary (next_state parser) in
    let target = target_here after ~tree:operand ~position:site in
    (Ast.Update (target, step, Prefix, site), after)
  | No_operator -> postfix parser

(* A postfix `++` or `--`, on the same line as its operand. *)
and postfix parser : Ast.expression * state =
  let site = current_position parser in
  let tree, after = call_or_member parser in
  let current = current_token after in
  let step : Ast.step option =
    if current.before = New_line then None
    else if current.kind = Punct "++" then Some Increment
    else if current.kind = Punct "--" then Some Decrement
    else None
  in
  match step with
  | Some step ->
    let target = target_here after ~tree ~position:site in
    (Ast.Update (target, step, Postfix, site), next_state after)
  | None -> (tree, after)

(* A primary and its members, indexes and calls, left to right; a `?.`
   anywhere makes the whole a Chain. *)
and call_or_member parser : Ast.expression * state =
  let rec more built state ~optional =
    let current = current_token state in
    let site = position_of_token current in
    match current.kind with
    | Punct "." ->
      let key, after = bridged (name_after_dot (next_state state)) in
      more (Class_desugaring.member_of state ~object_:built ~key ~at:site) after ~optional
    | Punct "?." -> (
      let onward = next_state state in
      match (current_token onward).kind with
      | Name text -> more (Ast.Optional_member (built, text, site)) (next_state onward) ~optional:true
      | Punct "[" ->
        let key, after_key = expression (next_state onward) in
        let closed = or_fault (expect_punct after_key "]") in
        more (Ast.Optional_index (built, key, site)) closed ~optional:true
      | Punct "(" ->
        let given, after = arguments onward in
        more (Ast.Optional_call (built, given, site)) after ~optional:true
      | other -> refuse_here onward ("expected a property's name, `[` or `(` after `?.`, found " ^ token_text other))
    | Punct "[" ->
      let key, after_key = expression (next_state state) in
      let closed = or_fault (expect_punct after_key "]") in
      more (Ast.Index (built, key, site)) closed ~optional
    | Punct "(" ->
      let given, after = arguments state in
      more (Ast.Call (built, given, site)) after ~optional
    | Template_whole _ | Template_head _ -> refuse_here state "unsupported: tagged templates"
    | _ -> ((if optional then Ast.Chain built else built), state)
  in
  let first, after = primary parser in
  more first after ~optional:false

and arguments parser = expression_list (next_state parser) ~close:")" ~what:"an argument"

(* Items up to [close], separated by commas, each an assignment or a
   spread; [what] names a missing item in the refusal of a hole. *)
and expression_list parser ~close ~what : Ast.element Rlist.t * state =
  let rec more state items =
    if is_punct state close then (Rlist.of_list (List.rev items), next_state state)
    else begin
      if is_punct state "," then refuse_here state ("unsupported: holes in an array (`,,`), or a missing " ^ what);
      let spreads = is_punct state "..." in
      let value, after = assignment (if spreads then next_state state else state) in
      let element = if spreads then Ast.Spread (value, current_position state) else Ast.Single value in
      if is_punct after "," then more (next_state after) (element :: items)
      else if is_punct after close then more after (element :: items)
      else refuse_here after ("expected `,` or `" ^ close ^ "`, found " ^ token_text (current_token after).kind)
    end
  in
  more parser []

and expression parser : Ast.expression * state =
  let tree, after = assignment parser in
  if is_punct after "," then refuse_here after "unsupported: the comma operator" else (tree, after)

(* A primary expression, chosen by its first token. A dispatcher, long
   because the forms are many. *)
and primary parser : Ast.expression * state =
  or_fault (refuse_unsupported_word parser);
  let current = current_token parser in
  let site = position_of_token current in
  let after = next_state parser in
  match current.kind with
  | Name "this" -> bridged (Class_desugaring.this_expression parser)
  | Name "super" -> super_expression parser
  | Number (number, spelling) -> (Ast.Number (number, spelling), after)
  | Text text -> (Ast.Text text, after)
  | Template_whole text -> (Ast.Template (Rlist.of_list [ text ], Rlist.empty, Rlist.empty), after)
  | Template_head text -> template_rest after ~head:text ~opens:current.opens
  | Name "true" -> (Ast.Boolean true, after)
  | Name "false" -> (Ast.Boolean false, after)
  | Name "null" -> (Ast.Null, after)
  | Name "undefined" -> (Ast.Undefined, after)
  | Name "new" -> (
    if is_punct after "." then refuse_here after "unsupported: `new.target`";
    let callee, after_callee = new_callee after in
    let given, after_given = if is_punct after_callee "(" then arguments after_callee else (Rlist.empty, after_callee) in
    match callee with
    | Ast.Name (name, _, _) when Rlist.contains ~eq:String.equal after_callee.class_names name -> (Ast.Call (callee, given, site), after_given)
    | _ -> (Ast.New (callee, given, site), after_given))
  | Name "function" -> function_expression after site
  | Name text -> if is_reserved text then refuse_here parser ("`" ^ text ^ "` can't start an expression") else (Ast.Name (text, Unresolved, site), after)
  | Punct "(" ->
    let tree, after_tree = expression after in
    (tree, or_fault (expect_punct after_tree ")"))
  | Punct "[" ->
    let items, after_items = expression_list after ~close:"]" ~what:"item" in
    (Ast.Array_lit (items, site), after_items)
  | Punct "{" -> object_rest after
  | Punct "/" -> refuse_here parser "unsupported: regular expressions"
  | Punct "#" -> or_fault (refusal_here parser Private_names)
  | Punct "@" -> refuse_here parser "unsupported: decorators"
  | other -> refuse_here parser ("expected an expression, found " ^ token_text other)

(* A function expression, [parser] at the token after `function`. A named
   one is wrapped in a call that declares its name, so its body can call
   itself by it. *)
and function_expression parser site : Ast.expression * state =
  let definition, after = function_rest parser site Expressed in
  let name = definition.function_name in
  if name = "" then (Ast.Function definition, after)
  else
    let self : Ast.declarator =
      { declarator_pattern = Leaf (To_name (name, Unresolved, site)); declarator_init = Initialized (Function definition); declarator_position = site }
    in
    let wrapper : Ast.function_definition =
      { function_name = ""; function_parameters = Rlist.empty; function_binding = Plain; function_names = Rlist.of_list [ name ];
        function_statements = Rlist.of_list [ Ast.Declare (Self_name, Rlist.of_list [ self ]); Ast.Return (Ast.Name (name, Unresolved, site)) ];
        function_capture = Captures; function_form = Ordinary; function_position = site }
    in
    (Ast.Call (Ast.Function wrapper, Rlist.empty, site), { after with functions = after.functions + 1 })

(* A function after `function`: its name (an expression's may be left
   out), its parameters and its body. The receiver of the code around it is
   restored after. *)
and function_rest parser position naming : Ast.function_definition * state =
  if is_punct parser "*" then or_fault (refusal_here parser Generators)
  else begin
    let name, after_name =
      match (current_token parser).kind with
      | Name _ -> bridged (name_here parser "a function's name")
      | _ -> ( match naming with Declared -> refuse_here parser "a function declaration without a name" | Expressed -> ("", parser))
    in
    let parameters, after_parameters = parameter_list { after_name with receiver = No_receiver } in
    let definition, after = function_body after_parameters ~name ~parameters ~position ~functions_before:after_name.functions in
    (definition, { after with receiver = parser.receiver })
  end

(* The callee of `new`: a primary and its members and indexes, no calls. *)
and new_callee parser : Ast.expression * state =
  let rec more built state =
    let current = current_token state in
    let site = position_of_token current in
    match current.kind with
    | Punct "." ->
      let key, after = bridged (name_after_dot (next_state state)) in
      more (Ast.Member (built, key, site)) after
    | Punct "[" ->
      let key, after_key = expression (next_state state) in
      let closed = or_fault (expect_punct after_key "]") in
      more (Ast.Index (built, key, site)) closed
    | _ -> (built, state)
  in
  let first, after = primary parser in
  more first after

(* An object literal after its `{`. *)
and object_rest parser : Ast.expression * state =
  let rec more state parts =
    if is_punct state "}" then (Ast.Object_lit (Rlist.of_list (List.rev parts)), next_state state)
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

(* An object literal's property: `key: value`, a method `key() {}`, or a
   name alone. *)
and property parser : Ast.property * state =
  let current = current_token parser in
  let site = position_of_token current in
  let next = (next_token parser).kind in
  let key =
    match current.kind with
    | Name (("get" | "set" | "async") as text) ->
      if next <> Punct ":" && next <> Punct "(" && next <> Punct "," && next <> Punct "}" then or_fault (refusal_here parser Accessors) else text
    | Name text | Text text -> text
    | Number (number, _) -> Number_text.text_for number
    | Punct "[" -> or_fault (refusal_here parser Computed_names)
    | Punct "*" -> or_fault (refusal_here parser Generators)
    | other -> refuse_here parser ("expected a property's name, found " ^ token_text other)
  in
  if key = "__proto__" && next = Punct ":" then refuse_here parser "unsupported: `__proto__:` in an object literal, which sets the object's prototype";
  let after_key = next_state parser in
  if is_punct after_key ":" then
    let value, after = assignment (next_state after_key) in
    ({ property_key = key; property_value = Scope_layout.with_name_given value key }, after)
  else if is_punct after_key "(" then
    let parameters, after_parameters = parameter_list { after_key with receiver = No_receiver } in
    let definition, after = function_body after_parameters ~name:key ~parameters ~position:site ~functions_before:after_key.functions in
    ({ property_key = key; property_value = Ast.Function definition }, { after with receiver = parser.receiver })
  else
    match current.kind with
    | Name text ->
      if is_reserved text then refuse_here parser ("`" ^ text ^ "` is a reserved word, not a name")
      else ({ property_key = text; property_value = Ast.Name (text, Unresolved, site) }, after_key)
    | _ -> or_fault (refusal_here after_key Colon_expected)

(* `super`: a call in a derived class's constructor, `super.method` in a
   derived class's method; refused anywhere else. *)
and super_expression parser : Ast.expression * state =
  let after = next_state parser in
  let refuse refusal = or_fault (Class_desugaring.class_refused parser refusal) in
  match parser.receiver with
  | Constructing { parent = Extends parent; super_calls; this_uses; _ } ->
    if is_punct after "." then refuse Super_method_in_constructor
    else if not (is_punct after "(") then refuse Super_unexpected
    else if super_calls > 0 then refuse Super_twice
    else if this_uses > 0 then refuse This_before_super
    else super_call parser parent
  | In_method ({ parent = Extends parent; _ } as code) ->
    if is_punct after "." then bridged (Class_desugaring.super_method parser ~code ~parent) else refuse Super_unexpected
  | In_static -> refuse Super_in_static
  | Constructing { parent = Base; _ } | In_method { parent = Base; _ } | No_receiver -> refuse Super_unexpected

(* `super(arguments)` in a constructor: the parent's constructor called
   with `this` first. *)
and super_call parser (parent : parsed_class) : Ast.expression * state =
  let site = current_position parser in
  let given, after = arguments (next_state parser) in
  let made = match after.receiver with Constructing now -> now | _ -> Crash.crash "Parser.super_call: the arguments are parsed in the constructor" in
  if made.this_uses > 0 then or_fault (Class_desugaring.class_refused parser This_before_super)
  else
    let this = Ast.Name ("this", Unresolved, site) in
    let construct = Ast.Name ("#construct " ^ parent.name, Unresolved, site) in
    (Ast.Call (construct, Rlist.concat (Rlist.of_list [ Ast.Single this ]) given, site), { after with receiver = Constructing { made with super_calls = made.super_calls + 1 } })

(* A template literal after its head: each `${expression}` and the text
   after it, to the tail. *)
and template_rest parser ~head ~opens : Ast.expression * state =
  let rec more state ~texts ~parts ~places =
    let part, after = expression state in
    let closing = current_token after in
    match closing.kind with
    | Template_middle text -> more (next_state after) ~texts:(text :: texts) ~parts:(part :: parts) ~places:(closing.opens :: places)
    | Template_tail text ->
      let in_order items = Rlist.of_list (List.rev items) in
      (Ast.Template (in_order (text :: texts), in_order (part :: parts), in_order places), next_state after)
    | other -> refuse_here after ("expected `}` to close a template's `${`, found " ^ token_text other)
  in
  more parser ~texts:[ head ] ~parts:[] ~places:[ opens ]

(* A binding pattern: an array or object pattern, or a name to declare or
   a target to assign. *)
and pattern parser mode : Ast.pattern * state =
  if is_punct parser "[" then array_pattern (next_state parser) mode
  else if is_punct parser "{" then object_pattern (next_state parser) mode
  else
    let site = current_position parser in
    match mode with
    | Declaring ->
      let name, after = bridged (name_here parser "a name to declare") in
      (Ast.Leaf (To_name (name, Unresolved, site)), after)
    | Assigning ->
      let tree, after = call_or_member parser in
      (Ast.Leaf (target_here after ~tree ~position:site), after)

(* An array pattern after its `[`: items, holes, and a rest last. *)
and array_pattern parser mode : Ast.pattern * state =
  let rec more state items ~rest =
    if is_punct state "]" then (Ast.Array_pattern (Rlist.of_list (List.rev items), rest), next_state state)
    else if is_punct state "," then more (next_state state) (Ast.Hole :: items) ~rest
    else if is_punct state "..." then begin
      let bound, after = pattern (next_state state) mode in
      if not (is_punct after "]") then refuse_here after "SyntaxError: Rest element must be last element";
      more after items ~rest:(Ast.Rest_of bound)
    end
    else
      let bound, after_pattern = pattern state mode in
      let default, after_default = default_after after_pattern bound in
      more (or_fault (after_part after_default "]" "an array pattern")) (Ast.Item (bound, default) :: items) ~rest
  in
  more parser [] ~rest:Ast.No_rest

(* An object pattern after its `{`: properties, and a rest last. *)
and object_pattern parser mode : Ast.pattern * state =
  let rec more state properties ~rest =
    if is_punct state "}" then (Ast.Object_pattern (Rlist.of_list (List.rev properties), rest), next_state state)
    else if is_punct state "..." then begin
      let bound, after = pattern (next_state state) mode in
      if not (Scope_layout.is_leaf bound) then
        refuse_here (next_state state) "SyntaxError: `...` must be followed by an assignable reference in assignment contexts";
      if not (is_punct after "}") then refuse_here after "SyntaxError: Rest element must be last element";
      more after properties ~rest:(Ast.Rest_of bound)
    end
    else begin
      let current = current_token state in
      let site = position_of_token current in
      let key =
        match current.kind with
        | Name text | Text text -> text
        | Number (number, _) -> Number_text.text_for number
        | Punct "[" -> or_fault (refusal_here state Computed_names)
        | other -> refuse_here state ("expected a property's name, found " ^ token_text other)
      in
      let after_key = next_state state in
      let bound, after_pattern =
        if is_punct after_key ":" then pattern (next_state after_key) mode
        else
          match current.kind with
          | Name text when Rlist.contains ~eq:String.equal parser.class_names text -> refuse_here state (class_redeclared text)
          | Name text when not (is_reserved text) -> (Ast.Leaf (To_name (text, Unresolved, site)), after_key)
          | _ -> or_fault (refusal_here after_key Colon_expected)
      in
      let default, after_default = default_after after_pattern bound in
      let property : Ast.property_pattern = { property_pattern_key = key; property_pattern_pattern = bound; property_pattern_default = default } in
      more (or_fault (after_part after_default "}" "an object pattern")) (property :: properties) ~rest
    end
  in
  more parser [] ~rest:Ast.No_rest

and declaration parser binding : Ast.statement * state =
  let declared, after = declarators (next_state parser) binding in
  (Ast.Declare (binding, declared), or_fault (end_of_statement after))

(* A `let` or `const`'s declarators, up to the first that no `,` follows. *)
and declarators parser binding : Ast.declarator Rlist.t * state =
  let rec more parser declared =
    let site = current_position parser in
    let bound, after_pattern = pattern parser Declaring in
    let declarator, after =
      if is_punct after_pattern "=" then
        let value, after = assignment (next_state after_pattern) in
        ({ Ast.declarator_pattern = bound; declarator_init = Initialized (Scope_layout.named_for value bound); declarator_position = site }, after)
      else if not (Scope_layout.is_leaf bound) then refuse_here after_pattern "SyntaxError: Missing initializer in destructuring declaration"
      else if binding = Ast.Const then refuse_here after_pattern "a `const` without a value"
      else ({ Ast.declarator_pattern = bound; declarator_init = Uninitialized; declarator_position = site }, after_pattern)
    in
    let declared = declarator :: declared in
    if is_punct after "," then more (next_state after) declared else (Rlist.of_list (List.rev declared), after)
  in
  more parser []

and if_statement parser : Ast.statement * state =
  let test, closed = parenthesized (next_state parser) in
  let yes, after_yes = body_statement closed in
  if is_word after_yes "else" then
    let no, after = body_statement (next_state after_yes) in
    (Ast.If (test, yes, no), after)
  else (Ast.If (test, yes, Ast.Empty), after_yes)

(* `name: statement`. A label on a loop is the loop's own; on anything else
   it wraps the statement. *)
and labelled_statement parser name : Ast.statement * state =
  if Rlist.contains ~eq:( = ) parser.enclosing (Loop_label name) || Rlist.contains ~eq:( = ) parser.enclosing (Block_label name) then
    refuse_here parser ("SyntaxError: Label '" ^ name ^ "' has already been declared");
  let after_colon = next_state (next_state parser) in
  let enclosure = if is_loop_start after_colon then Loop_label name else Block_label name in
  let number = List.length (label_names parser.enclosing) in
  let body, after = body_statement (state_inside after_colon enclosure) in
  let labelled =
    match body with
    | Ast.While loop -> Ast.While { loop with while_labels = Rlist.append loop.while_labels number }
    | Ast.For loop -> Ast.For { loop with for_labels = Rlist.append loop.for_labels number }
    | Ast.For_of loop -> Ast.For_of { loop with for_of_labels = Rlist.append loop.for_of_labels number }
    | other -> Ast.Labelled (number, other)
  in
  (labelled, state_outside ~inner:after ~outer:parser)

(* `for (init; test; update) body`, or a `for ... of` (iteration_rest). *)
and loop_statement parser : Ast.statement * state =
  let functions_before = parser.functions in
  let onward = or_fault (expect_punct (next_state parser) "(") in
  let binding = if is_word onward "let" then Bound Ast.Let else if is_word onward "const" then Bound Ast.Const else Unbound in
  let past_binding = after_binding (next_state onward) in
  match binding with
  | Bound binding when is_word past_binding "of" -> iteration_rest (next_state onward) binding
  | Bound _ when is_word past_binding "in" -> refuse_here onward "unsupported: `for ... in` (use `for ... of` over Object.keys)"
  | _ ->
    let init, after_init =
      match binding with
      | Bound binding ->
        let declared, after = declarators (next_state onward) binding in
        (Ast.Declare (binding, declared), after)
      | Unbound when is_punct onward ";" -> (Ast.Empty, onward)
      | Unbound ->
        let value, after = expression onward in
        (Ast.Expression value, after)
    in
    let past_init = or_fault (expect_punct after_init ";") in
    let test, after_test =
      if is_punct past_init ";" then (Ast.Always, past_init)
      else
        let value, after = expression past_init in
        (Ast.Tested value, after)
    in
    let past_test = or_fault (expect_punct after_test ";") in
    let update, after_update =
      if is_punct past_test ")" then (Ast.No_update, past_test)
      else
        let value, after = expression past_test in
        (Ast.Updated value, after)
    in
    let closed = or_fault (expect_punct after_update ")") in
    let body, after_body = body_statement (state_inside closed Looping) in
    let after = state_outside ~inner:after_body ~outer:closed in
    let names = or_fault (Scope_layout.scope_names Rlist.empty (Rlist.of_list [ init ])) in
    let loop : Ast.for_loop =
      { for_labels = Rlist.empty; for_names = names; for_init = init; for_test = test; for_update = update; for_body = body;
        for_capture = capture_since after functions_before }
    in
    (Ast.For loop, after)

(* A `for ... of`, from its pattern on. *)
and iteration_rest parser binding : Ast.statement * state =
  let site = current_position parser in
  let bound, after_pattern = pattern parser Declaring in
  let names = Ast.pattern_names bound in
  Option.iter (fun name -> raise (Fault (Scope_layout.redeclaration site name))) (Scope_layout.repeated_name names);
  let iterable, after_iterable = assignment (next_state after_pattern) in
  let closed = or_fault (expect_punct after_iterable ")") in
  let functions_before = closed.functions in
  let body, after_body = body_statement (state_inside closed Looping) in
  let after = state_outside ~inner:after_body ~outer:closed in
  (* A function in the pattern's defaults captures too. *)
  let capture = if after_pattern.functions > parser.functions then Ast.Captures else capture_since after functions_before in
  let loop : Ast.for_of_loop =
    { for_of_labels = Rlist.empty; for_of_binding = binding; for_of_pattern = bound; for_of_names = names; for_of_iterable = iterable;
      for_of_body = body; for_of_capture = capture; for_of_position = site }
  in
  (Ast.For_of loop, after)

(* `switch (discriminant) { cases }`. Its cases' statements share one scope. *)
and switch_statement parser : Ast.statement * state =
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
          (Ast.Matches value, or_fault (expect_punct after ":"))
        else if is_word state "default" then begin
          if seen_default then refuse_here state "SyntaxError: More than one default clause in switch statement";
          (Ast.Otherwise, or_fault (expect_punct (next_state state) ":"))
        end
        else refuse_here state ("expected `case`, `default` or `}` in a `switch`, found " ^ token_text (current_token state).kind)
      in
      let statements, after = statements_until after_test ~closes:case_ends ~unended:"a `switch` that never ends (expected `}`)" in
      let case : Ast.case = { case_test = test; case_statements = statements } in
      let is_default = match test with Ast.Otherwise -> true | Ast.Matches _ -> false in
      more after ~seen_default:(seen_default || is_default) (case :: cases)
  in
  let cases, closing = more opened ~seen_default:false [] in
  let statements = List.fold_left (fun all (case : Ast.case) -> Rlist.concat all case.case_statements) Rlist.empty cases in
  let scoping = or_fault (Scope_layout.scoping_of statements) in
  let switched : Ast.switch_statement =
    { switch_discriminant = discriminant; switch_cases = Rlist.of_list cases; switch_scoping = scoping; switch_capture = capture_since closing functions_before }
  in
  (Ast.Switch switched, state_outside ~inner:(next_state closing) ~outer:parser)

(* `try` with its block, then `catch`, `finally` or both. *)
and try_statement parser : Ast.statement * state =
  let tried, after_block = block (next_state parser) in
  let handler, after_handler = if is_word after_block "catch" then catch_clause after_block else (Ast.Uncaught, after_block) in
  let finalizer, after =
    if is_word after_handler "finally" then
      let final_block, after = block (next_state after_handler) in
      (Ast.Finally final_block, after)
    else (Ast.No_finally, after_handler)
  in
  match (handler, finalizer) with
  | Uncaught, No_finally -> refuse_here after "SyntaxError: Missing catch or finally after try"
  | _ -> (Ast.Try { block = tried; handler; finalizer }, after)

(* `catch`, with its binding or without, and its block. The binding's names
   may not be declared twice, in the binding or again in the block. *)
and catch_clause parser : Ast.try_statement_handler * state =
  let site = current_position parser in
  let functions_before = parser.functions in
  let onward = next_state parser in
  let redeclared name = raise (Fault (Scope_layout.redeclaration site name)) in
  if is_punct onward "(" then begin
    let bound, after_pattern = pattern (next_state onward) Declaring in
    let closed = or_fault (expect_punct after_pattern ")") in
    let names = Ast.pattern_names bound in
    Option.iter redeclared (Scope_layout.repeated_name names);
    let body, after = block closed in
    (match body.block_scoping with
     | Scoped declared -> Rlist.iter names (fun name -> if Rlist.contains ~eq:String.equal declared name then redeclared name)
     | Unscoped -> ());
    let clause : Ast.catch_clause =
      { catch_parameter = Ast.Bound bound; catch_names = names; catch_body = body; catch_capture = capture_since after functions_before; catch_position = site }
    in
    (Ast.Caught clause, after)
  end
  else
    let body, after = block onward in
    let clause : Ast.catch_clause =
      { catch_parameter = Ast.Unbound; catch_names = Rlist.empty; catch_body = body; catch_capture = body.block_capture; catch_position = site }
    in
    (Ast.Caught clause, after)

(* The program: statements to the end, scoped as a block's. *)
let program parser : Ast.program =
  let rec more parser listed =
    if is_end parser then (Rlist.of_list (List.rev listed), parser)
    else
      let each, after = statement parser in
      more after (each :: listed)
  in
  let statements, ended = more parser [] in
  let names = or_fault (Scope_layout.scope_names Rlist.empty statements) in
  { block_statements = statements; block_scoping = Scoped names; block_capture = capture_since ended 0 }

(* The text's tree before ScopeLayout's slots are resolved, or the first
   fault: the lexer's, a class named twice, or the parser's. The one place
   [Fault] is caught. *)
let unresolved_program_of text : (Ast.program, Lexer.fault) result =
  let* tokens = Lexer.tokens_of text in
  let* class_names = Class_desugaring.class_names_in tokens in
  match program (start tokens ~class_names) with tree -> Ok tree | exception Fault fault -> Error fault
