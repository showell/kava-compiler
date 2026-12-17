(* Cut over from the transpiler's output for js/roc/Parser.roc at commit
   18dec86; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

(* Recursive descent, one function per statement form and per precedence
   level. A parse step takes the state at its first token and gives its
   value and the state after it, as a pair.

   Faults: a parse that fails raises [Fault] where it fails, and the one
   entry, [parsed_program], catches it and returns the fault as its
   result. Nothing outside this module sees the exception: parser.mli does
   not export it, and no other module raises or catches it. The modules the
   parser calls (ParserBasics, ScopeLayout) return their faults as results,
   which [or_fault] raises; ClassDesugaring reads no parser state: its
   refusals are values (a class_refusal, or constructor_refusal's option),
   which [class_refusal_here] raises here. Its declared_class_names, the
   pass before the parse, gives a result the entry binds with `let*`.

   A class's tokens are read here too (its parent, its methods' names,
   `this` and `super`); ClassDesugaring builds the desugared trees. *)

open Roc
open Try_syntax
open Parser_basics

exception Fault of Lexer.fault

module Name_set = Set.Make (String)

(* A result's value, or its fault raised. *)
let or_fault = function Ok value -> value | Error fault -> raise (Fault fault)

(* A fault at the current token. *)
let refuse_here parser why = raise (Fault (fault_here parser why))

(* [step] parsed one level deeper, and the state after it at [parser]'s
   depth again; past Parser_basics.nesting_limit, refused. The parser's
   every cycle (a statement inside a statement, an expression inside an
   expression, a prefix operator's operand, `**`'s right side, `new`'s
   callee, a bracketed pattern inside a pattern) passes through it, so no
   program nests the parse, or a pass after it, deeper than the limit. *)
let nested parser step =
  if parser.depth >= nesting_limit then
    refuse_here parser ("unsupported: nesting deeper than " ^ string_of_int nesting_limit ^ " levels (each statement or expression inside another is a level; `function () { return x; }` is two)");
  let value, after = step { parser with depth = parser.depth + 1 } in
  (value, { after with depth = parser.depth })

type jump = Breaking | Continuing

type pattern_mode = Declaring | Assigning

(* An operator a binary level reads: its spelling and its tree. *)
type operator_spelling = { punct : string; operator : Ast.binary_operator }

(* What a unary expression starts with, when it starts with one: an
   operator, or `++` or `--`. *)
type unary_prefix = Operator of Ast.unary_operator | Prefixed of Ast.step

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

(* The bytes from [first]'s current token to the last token consumed
   before [after] (F6). *)
let node_span (first : state) (after : state) : Ast.span = { start_offset = (current_position first).offset; end_offset = consumed_end after }

(* One left-associative level of binary operators: [operand] parses each
   side, and [operators] are the level's spellings. Each Binary spans from
   the level's first token. *)
let binary_level parser (operators : operator_spelling list) operand : Ast.expression * state =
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

(* An operand of `**`, from [start], its first token: a number literal
   (negated or in parentheses or not) that is whole but spelled with a
   decimal point or an exponent is refused, so a whole power is always
   spelled as an integer. *)
let check_power_operand ~start ~operand =
  let is_literal : bool = match (operand : Ast.expression) with Number _ | Unary { operator = Negate; operand = Number _; _ } -> true | _ -> false in
  let rec past_signs state = if is_punct state "(" || is_punct state "-" then past_signs (next_state state) else state in
  let state = past_signs start in
  match (current_token state).kind with
  | Number (number, Decimal) when is_literal && Float.floor number = number ->
    refuse_here state ("`**` takes a whole number spelled as an integer: write `" ^ Number_text.number_text number ^ "`, with no decimal point or exponent")
  | _ -> ()

(* The target an assignment's left side names; anything else is refused at
   [position], the left side's start. *)
let assignment_target (tree : Ast.expression) position : Ast.target =
  let refuse why = raise (Fault (fault_at position why)) in
  match tree with
  | Name (text, slot, name_position) -> To_name (text, slot, name_position)
  | Member { receiver; key; _ } -> To_member (receiver, key)
  | Index { receiver; key; position; span } -> To_index { receiver; key; position; span }
  | Array_lit _ | Object_lit _ -> refuse "unsupported: destructuring"
  | Chain _ -> refuse "SyntaxError: Invalid left-hand side in assignment"
  | _ -> refuse "this can't be assigned to"

(* [tree] as an assignment's or an update's target, at [position]: never
   `this`, a class's name or a class's static method. *)
let target_here parser ~tree ~position : Ast.target =
  let target = assignment_target tree position in
  let refuse why = raise (Fault (fault_at position why)) in
  match target with
  | To_name (text, _, _) ->
    if text = "this" then refuse "SyntaxError: Invalid left-hand side in assignment"
    else if is_class_name parser text then refuse (Class_desugaring.class_refusal (Assigns_class text))
    else if Class_desugaring.is_static_name text then refuse (Class_desugaring.class_refusal Assigns_static)
    else target
  | To_member _ | To_index _ -> target

(* An anonymous function takes the name it is bound to. *)
let with_name_given (tree : Ast.expression) name : Ast.expression =
  match tree with
  | Function ({ name = None; _ } as definition) -> Function { definition with name = Some name }
  | _ -> tree

let with_pattern_name (tree : Ast.expression) (bound : Ast.pattern) = match bound with Leaf (To_name (name, _, _)) -> with_name_given tree name | _ -> tree

let is_leaf (bound : Ast.pattern) : bool = match bound with Leaf _ -> true | _ -> false

(* The function count a class declaration adds, as the Roc counts it. *)
let desugared_functions = 2

(* A class refusal (its text is Class_desugaring's) as a fault at the
   current token. *)
let class_refusal_here parser refusal = refuse_here parser (Class_desugaring.class_refusal refusal)

(* A class's parent: `extends` a class declared above in this scope or
   one around it, or none. A class declared above in a scope that has
   ended is refused by name. *)
let class_parent parser : Class_desugaring.parent * state =
  if is_word parser "extends" then
    let onward = next_state parser in
    match (current_token onward).kind with
    | Name text -> (
      match parsed_class_named parser text with
      | Some parent -> (Extends parent, next_state onward)
      | None when String_set.mem text parser.parsed_class_names -> class_refusal_here onward (Extends_out_of_scope text)
      | None -> class_refusal_here onward Extends_other)
    | _ -> class_refusal_here onward Extends_other
  else (Base, parser)

(* A method's name, or the refusal of what stands where one should. *)
let method_key parser : string =
  let after = next_token parser in
  let refuse refusal = class_refusal_here parser refusal in
  let ends_a_field = match after.kind with Punct ("=" | ";" | "}") -> true | _ -> false in
  match (current_token parser).kind with
  | Name text when after.kind = Punct "(" -> text
  | Name ("get" | "set" | "async") -> refuse Accessors
  | Name _ ->
    if ends_a_field || after.before = New_line then refuse Fields
    else refuse_here (next_state parser) "expected `(` after a method's name"
  | Punct "#" -> refuse Private
  | Punct "[" -> refuse Computed_names
  | Punct "*" -> refuse Generators
  | Punct "{" -> refuse Static_blocks
  | Text _ | Number _ -> refuse Named_by_literal
  | other -> refuse_here parser ("expected a method's name, found " ^ token_text other)

(* `this`: marked used in a constructor, read in a method, refused elsewhere. *)
let this_expression parser : Ast.expression * state =
  let this = Ast.Name ("this", Unresolved, current_position parser) in
  let after = next_state parser in
  match parser.receiver with
  | Constructing code -> (this, { after with receiver = Constructing { code with this_used = true } })
  | In_method _ -> (this, after)
  | In_static -> class_refusal_here parser This_in_static
  | Outside_class_members -> class_refusal_here parser This_outside

(* `super.method` in a method, [code] the method's and [parent] its class's
   parent: refused unless the parent has the method. *)
let super_method parser ~(code : Class_desugaring.class_code) ~(parent : Class_desugaring.parsed_class) : Ast.expression * state =
  let site = current_position parser in
  let method_name, after = or_fault (property_name (next_state (next_state parser))) in
  if Class_desugaring.String_set.mem method_name parent.methods then
    let named = { code with supers = Long_lists.append code.supers [ method_name ] } in
    let span : Ast.span = { start_offset = site.offset; end_offset = (current_token parser).end_offset } in
    (Class_desugaring.super_member ~parent_name:parent.name ~method_name ~position:site ~span, { after with receiver = In_method named })
  else class_refusal_here parser (Super_method_unknown method_name)

(* A member read: a class's static method by its desugared name, any other
   as a member. *)
let member_read parser ~receiver ~key ~position ~span : Ast.expression =
  let static_name =
    match receiver with
    | Ast.Name (class_name, _, _) when is_class_name parser class_name -> (
      match parsed_class_named parser class_name with
      | Some parsed when List.mem key parsed.statics -> Some (Class_desugaring.static_name class_name key)
      | _ -> None)
    | _ -> None
  in
  match static_name with Some name -> Ast.Name (name, Unresolved, position) | None -> Ast.Member { receiver; key; position; span }

(* `break` or `continue`, with its label if one follows on the same line. *)
let jump parser jumping : Ast.statement * state =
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

(* One statement, chosen by its first token. A dispatcher, long because the
   statement forms are many; each form with more than a few steps has its
   own function. *)
let rec statement parser : Ast.statement * state = nested parser statement_form

and statement_form parser : Ast.statement * state =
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
    | Name "function" -> function_declaration parser
    | Name "if" -> if_statement parser
    | Name "while" ->
      let test, closed = parenthesized (next_state parser) in
      let body, after = body_statement (state_inside closed Looping) in
      (Ast.While { test = test; body = body; order = Test_first; labels = [] }, state_outside ~inner:after ~outer:parser)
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
    | Name "try" -> try_statement parser
    | Name "switch" -> switch_statement parser
    | Name "throw" ->
      let onward = next_state parser in
      if (current_token onward).before = New_line then refuse_here onward "SyntaxError: Illegal newline after throw";
      let value, after = expression onward in
      (Ast.Throw (value, current.position), or_fault (end_of_statement after))
    | Name "break" -> jump parser Breaking
    | Name "continue" -> jump parser Continuing
    | _ ->
      let value, after = expression parser in
      (Ast.Expression value, or_fault (end_of_statement after))
  end

(* Statements up to the first token [closes] accepts, which is left; the
   end of the program before it is refused with [unended]. *)
and statements_until parser ~closes ~unended : Ast.statement list * state =
  let rec more parser listed =
    if closes parser then (List.rev listed, parser)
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
  let scope = Option.map Ast.parsed_scope (or_fault (Scope_layout.statements_scope statements)) in
  (* A class declared in the block is in scope only inside it. *)
  ({ statements = statements; scope; captures = capture_since closing functions_before }, { (next_state closing) with classes = parser.classes })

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
  let parent, after_heading = class_parent (next_state named) in
  let opened = or_fault (expect_punct after_heading "{") in
  let body, after_body = class_body opened parent in
  let keyword_span : Ast.span = { start_offset = site.offset; end_offset = (current_token parser).end_offset } in
  let desugared = Class_desugaring.class_desugared ~name ~parent ~body ~position:site ~span:keyword_span ~next_number:after_body.next_number in
  (* A name is declared once: declared_class_names refused a repeat before
     the parse began, so a class already here is a broken invariant, never
     a later class quietly replacing the first. *)
  if String_map.mem name after_body.classes then invalid_arg "Parser.class_declaration: a class name parsed twice, which declared_class_names refuses first";
  let after =
    { after_body with
      functions = after_body.functions + desugared_functions;
      next_number = desugared.next_number;
      classes = String_map.add name desugared.parsed_class after_body.classes;
      parsed_class_names = String_set.add name after_body.parsed_class_names;
      class_table = Class_desugaring.class_added after_body.class_table ~keyword:site desugared.entry }
  in
  (Ast.Declare (Ast.Let, desugared.declarators), after)

(* A class's members up to its `}`: the constructor, the methods and the
   static methods, each parsed as a function with its receiver. *)
and class_body parser parent : Class_desugaring.class_body * state =
  (* The statics' keys so far, in a table: not a scan of the statics at
     each static. *)
  let static_keys = Hashtbl.create 8 in
  let rec more state ~constructor ~methods ~statics ~supers =
    if is_punct state "}" then
      let body : Class_desugaring.class_body =
        { constructor; methods = List.rev methods; statics = List.rev statics; supers }
      in
      (body, next_state state)
    else if is_end state then class_refusal_here state Never_ends
    else if is_punct state ";" then more (next_state state) ~constructor ~methods ~statics ~supers
    else begin
      let is_static : bool = is_word state "static" && (next_token state).kind <> Punct "(" in
      let key_at = if is_static then next_state state else state in
      let key = method_key key_at in
      let refuse refusal = class_refusal_here key_at refusal in
      let code : Class_desugaring.class_code = { parent; this_used = false; super_called = false; supers = [] } in
      let receiver = if is_static then In_static else if key = "constructor" then Constructing code else In_method code in
      let after_key = next_state key_at in
      let parameters, after_parameters = parameter_list { after_key with receiver } in
      let written, after_member =
        function_body after_parameters ~name:(Some key) ~parameters ~position:(current_position key_at) ~functions_before:after_key.functions
      in
      let state = { after_member with receiver = parser.receiver } in
      match after_member.receiver with
      | Constructing made ->
        (match constructor with Class_desugaring.Declared _ -> refuse Two_constructors | Class_desugaring.Default -> ());
        Option.iter refuse (Class_desugaring.constructor_refusal ~definition:written ~made);
        more state ~constructor:(Class_desugaring.Declared written) ~methods ~statics ~supers
      | In_method made -> more state ~constructor ~methods:((key, written) :: methods) ~statics ~supers:(Long_lists.append supers made.supers)
      | In_static ->
        if Hashtbl.mem static_keys key then refuse (Two_statics key);
        Hashtbl.replace static_keys key ();
        more state ~constructor ~methods ~statics:((key, written) :: statics) ~supers
      | Outside_class_members -> invalid_arg "Parser.class_body: a member's parse lost the receiver it was given"
    end
  in
  more parser ~constructor:Class_desugaring.Default ~methods:[] ~statics:[] ~supers:[]

(* A function's body after its parameters: its block, parsed with none of
   the enclosing code's labels or loops, and its names. *)
and function_body parser ~name ~parameters ~position ~functions_before : Ast.function_definition * state =
  let body, after = block { parser with enclosing = [] } in
  let locals = or_fault (Scope_layout.scope_names (Ast.parameter_names parameters) body.statements) in
  let definition : Ast.function_definition =
    { name = name; parameters = parameters; locals; base = Binding.unminted;
      statements = body.statements; captures = capture_since after functions_before; form = Ordinary;
      position = position; number = after.next_number }
  in
  (definition, { after with functions = after.functions + 1; next_number = after.next_number + 1; enclosing = parser.enclosing })

(* `(a, [b, c] = d, ...rest)`: the names in order, each once, and the
   binding, Plain when every parameter is a name with no default. *)
and parameter_list parser : Ast.parameters * state =
  (* [names] is newest first; [seen] holds their names, so each check is
     a set lookup and the list is reversed once, at the `)`. *)
  let rec more state ~names ~seen ~items ~rest ~plain =
    if is_punct state ")" then
      let binding = if plain then Ast.Plain else Ast.Patterned { items = List.rev items; rest } in
      (({ names = List.rev names; binding } : Ast.parameters), next_state state)
    else begin
      let rests = is_punct state "..." in
      let bound, after_pattern = pattern (if rests then next_state state else state) Declaring in
      let add (names, seen) (bound : Ast.parameter_name) =
        if Name_set.mem bound.name seen then refuse_here state ("unsupported: two parameters named `" ^ bound.name ^ "`")
        else (bound :: names, Name_set.add bound.name seen)
      in
      let names, seen = List.fold_left add (names, seen) (Ast.pattern_bindings bound) in
      if rests then begin
        if not (is_punct after_pattern ")") then refuse_here after_pattern "SyntaxError: Rest parameter must be last formal parameter";
        more after_pattern ~names ~seen ~items ~rest:(Some bound) ~plain:false
      end
      else
        let default, after_default = default_after after_pattern bound in
        let plain = plain && match (bound, default) with Leaf _, None -> true | _ -> false in
        let item : Ast.defaulted_pattern = { pattern = bound; default } in
        more (or_fault (after_part after_default ")" "the parameters")) ~names ~seen ~items:(item :: items) ~rest ~plain
    end
  in
  more (or_fault (expect_punct parser "(")) ~names:[] ~seen:Name_set.empty ~items:[] ~rest:None ~plain:true

(* `= value` after a pattern, or no default. *)
and default_after parser bound : Ast.expression option * state =
  if is_punct parser "=" then
    let value, after = assignment (next_state parser) in
    (Some (with_pattern_name value bound), after)
  else (None, parser)

(* An arrow function; a pattern assigned (`[a, b] = c`); or a conditional,
   with an assignment operator and its value after it or not. *)
and assignment parser : Ast.expression * state = nested parser assignment_form

and assignment_form parser : Ast.expression * state =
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
    let operator_token = current_token after_left in
    match assignment_operator operator_token.kind with
    | None -> (left, after_left)
    | Some operator ->
      let target = target_here after_left ~tree:left ~position:site in
      let value, after = assignment (next_state after_left) in
      let value = match target with To_name (text, _, _) -> with_name_given value text | To_member _ | To_index _ -> value in
      (Ast.Assign { target; operator; value; position = site; operator_position = operator_token.position; span = node_span parser after }, after)

(* `x => body` or `(parameters) => body`, the body a block or an expression. *)
and arrow parser : Ast.expression * state =
  let site = current_position parser in
  let functions_before = parser.functions in
  let parameters, after_parameters =
    match (current_token parser).kind with
    | Name _ ->
      let name, after = or_fault (name_here parser "a parameter's name") in
      (({ names = [ { name; position = site } ]; binding = Ast.Plain } : Ast.parameters), after)
    | _ -> parameter_list parser
  in
  let onward = or_fault (expect_punct after_parameters "=>") in
  if is_punct onward "{" then
    let definition, after = function_body onward ~name:None ~parameters ~position:site ~functions_before in
    (Ast.Function definition, after)
  else
    let value, after = assignment onward in
    let definition : Ast.function_definition =
      { name = None; parameters = parameters; locals = Ast.parameter_names parameters; base = Binding.unminted;
        statements = [ Ast.Return value ]; captures = capture_since after functions_before; form = Ordinary;
        position = site; number = after.next_number }
    in
    (Ast.Function definition, { after with functions = after.functions + 1; next_number = after.next_number + 1 })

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
  or_fault (refuse_operator after ([ "=="; "!=" ]) "unsupported: loose equality, use `===` or `!==`");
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
    | Name name when is_class_name class_at name ->
      (Ast.Instance_of (tree, Ast.Name (name, Unresolved, current_position class_at), name, site), next_state class_at)
    | _ -> class_refusal_here after Instanceof_other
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
    let power, after = nested raised exponent in
    check_power_operand ~start:parser ~operand:base;
    check_power_operand ~start:raised ~operand:power;
    (Ast.Binary { operator = Power; left = base; right = power; position = site; span = node_span parser after }, after)
  end
  else (base, after_base)

and unary parser : Ast.expression * state =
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
    let target = target_here after ~tree:operand ~position:site in
    (Ast.Update { target; step; fixity = Prefix; position = site; operator_position = site; span = node_span parser after }, after)
  | None -> postfix parser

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
    (Ast.Update { target; step; fixity = Postfix; position = site; operator_position = current.position; span = node_span parser (next_state after) }, next_state after)
  | None -> (tree, after)

(* A primary and its members, indexes and calls, left to right; a `?.`
   anywhere makes the whole a Chain. *)
and call_or_member parser : Ast.expression * state =
  let rec more built state ~optional =
    let current = current_token state in
    let site = current.position in
    match current.kind with
    | Punct "." ->
      let key, after = or_fault (property_name (next_state state)) in
      more (member_read state ~receiver:built ~key ~position:site ~span:(node_span parser after)) after ~optional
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

and arguments parser = expression_list (next_state parser) ~close:")" ~what:"an argument"

(* Items up to [close], separated by commas, each an assignment or a
   spread; [what] names a missing item in the refusal of a hole. *)
and expression_list parser ~close ~what : Ast.element list * state =
  let rec more state items =
    if is_punct state close then (List.rev items, next_state state)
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
  let site = current.position in
  let after = next_state parser in
  match current.kind with
  | Name "this" -> this_expression parser
  | Name "super" -> super_expression parser
  | Number (number, spelling) -> (Ast.Number (number, spelling, site), after)
  | Text text -> (Ast.Text text, after)
  | Template_whole text -> (Ast.Template ([ text ], [], []), after)
  | Template_head (text, substitution_place) -> template_rest after ~head:text ~substitution_place
  | Name "true" -> (Ast.Boolean true, after)
  | Name "false" -> (Ast.Boolean false, after)
  | Name "null" -> (Ast.Null, after)
  | Name "undefined" -> (Ast.Undefined, after)
  | Name "new" -> (
    if is_punct after "." then refuse_here after "unsupported: `new.target`";
    let callee, after_callee = nested after new_callee in
    (* `new Set<i64>(...)` would be read as JavaScript reads it, the
       comparisons `(new Set < i64) > (...)`: a type argument is refused at
       its `<`, and the comparison is still written `(new Set()) < x`. *)
    (match callee with Ast.Name _ when is_punct after_callee "<" -> refuse_here after_callee (Shared_refusal.refusal_text New_type_arguments) | _ -> ());
    let given, after_given = if is_punct after_callee "(" then arguments after_callee else ([], after_callee) in
    match callee with
    | Ast.Name (name, _, _) when is_class_name after_callee name -> (Ast.Call { callee; arguments = given; position = site; span = node_span parser after_given }, after_given)
    | _ -> (Ast.New (callee, given, site), after_given))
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

(* `function name(parameters) { body }` as a statement: its name is required. *)
and function_declaration parser : Ast.statement * state =
  let site = current_position parser in
  let onward = next_state parser in
  let name, after_name =
    match function_name onward with
    | Some name, after -> (name, after)
    | None, _ -> refuse_here onward "a function declaration without a name"
  in
  let definition, after = function_rest after_name ~receiver:parser.receiver ~name:(Some name) ~position:site in
  (Ast.Function_declaration { definition = { definition with name }; slot = Unresolved }, after)

(* A function expression, [parser] at the token after `function`. A named
   one is wrapped in a call that declares its name, so its body can call
   itself by it. *)
and function_expression parser site : Ast.expression * state =
  let name, after_name = function_name parser in
  let definition, after = function_rest after_name ~receiver:parser.receiver ~name ~position:site in
  match name with
  | None -> (Ast.Function definition, after)
  | Some name ->
    (* The wrapper function, its own name and its return are the parser's,
       with no text of their own: Desugared, so no key of C1 and no reader
       fact at `function` is theirs (the wrapper call at `function` is
       Written and keyed there, and the function it wraps holds the
       reader's facts). *)
    let desugared_site = { site with origin = Desugared } in
    let self : Ast.declarator =
      { pattern = Leaf (To_name (name, Unresolved, desugared_site)); init = Some (Function definition); position = site }
    in
    let wrapper : Ast.function_definition =
      { name = None; parameters = { names = []; binding = Plain }; locals = [ name ]; base = Binding.unminted;
        statements = [ Ast.Declare (Self_name, [ self ]); Ast.Return (Ast.Name (name, Unresolved, desugared_site)) ];
        captures = true; form = Ordinary; position = desugared_site; number = after.next_number }
    in
    (Ast.Call { callee = Ast.Function wrapper; arguments = []; position = site; span = { start_offset = site.offset; end_offset = consumed_end after } }, { after with functions = after.functions + 1; next_number = after.next_number + 1 })

(* The name after `function`, if one is there, and the state after it; a
   generator (`function*`) is refused. The one home of both checks, for
   declarations and expressions alike. *)
and function_name parser : string option * state =
  if is_punct parser "*" then or_fault (refusal_here parser Generators)
  else
    match (current_token parser).kind with
    | Name _ ->
      let name, after = or_fault (name_here parser "a function's name") in
      (Some name, after)
    | _ -> (None, parser)

(* A function's parameters and body, [parser] at its `(`; the parameters
   and body are parsed outside any class member, and the state after has
   [receiver], the enclosing code's, again. *)
and function_rest parser ~receiver ~name ~position : Ast.function_definition * state =
  let parameters, after_parameters = parameter_list { parser with receiver = Outside_class_members } in
  let definition, after = function_body after_parameters ~name ~parameters ~position ~functions_before:parser.functions in
  (definition, { after with receiver })

(* The callee of `new`: a primary and its members and indexes, no calls. *)
and new_callee parser : Ast.expression * state =
  let rec more built state =
    let current = current_token state in
    let site = current.position in
    match current.kind with
    | Punct "." ->
      let key, after = or_fault (property_name (next_state state)) in
      more (Ast.Member { receiver = built; key; position = site; span = node_span parser after }) after
    | Punct "[" ->
      let key, after_key = expression (next_state state) in
      let closed = or_fault (expect_punct after_key "]") in
      more (Ast.Index { receiver = built; key; position = site; span = node_span parser closed }) closed
    | _ -> (built, state)
  in
  let first, after = primary parser in
  more first after

(* An object literal after its `{`, which is at [site]. *)
and object_rest parser site : Ast.expression * state =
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

(* An object literal's property: `key: value`, a method `key() {}`, or a
   name alone. *)
and property parser : Ast.property * state =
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
    let parameters, after_parameters = parameter_list { after_key with receiver = Outside_class_members } in
    let definition, after = function_body after_parameters ~name:(Some key) ~parameters ~position:site ~functions_before:after_key.functions in
    ({ key = key; value = Ast.Function definition }, { after with receiver = parser.receiver })
  else
    match current.kind with
    | Name text ->
      if is_reserved text then refuse_here parser ("`" ^ text ^ "` is a reserved word, not a name")
      else ({ key = text; value = Ast.Name (text, Unresolved, site) }, after_key)
    | _ -> or_fault (refusal_here after_key Colon_expected)

(* `super`: a call in a derived class's constructor, `super.method` in a
   derived class's method; refused anywhere else. *)
and super_expression parser : Ast.expression * state =
  let after = next_state parser in
  let refuse refusal = class_refusal_here parser refusal in
  match parser.receiver with
  | Constructing { parent = Extends parent; super_called; this_used; _ } ->
    if is_punct after "." then refuse Super_method_in_constructor
    else if not (is_punct after "(") then refuse Super_unexpected
    else if super_called then refuse Super_twice
    else if this_used then refuse This_before_super
    else super_call parser parent
  | In_method ({ parent = Extends parent; _ } as code) ->
    if is_punct after "." then super_method parser ~code ~parent else refuse Super_unexpected
  | In_static -> refuse Super_in_static
  | Constructing { parent = Base; _ } | In_method { parent = Base; _ } | Outside_class_members -> refuse Super_unexpected

(* `super(arguments)` in a constructor: the parent's constructor called
   with `this` first. *)
and super_call parser (parent : Class_desugaring.parsed_class) : Ast.expression * state =
  let site = current_position parser in
  let given, after = arguments (next_state parser) in
  let made = match after.receiver with Constructing now -> now | _ -> invalid_arg "Parser.super_call: the arguments lost the constructor's receiver" in
  if made.this_used then class_refusal_here parser This_before_super
  else
    (* `this` and the parent's constructor are the parser's, with no text of
       their own: Desugared, beside the Written call at `super`. *)
    let desugared_site = { site with origin = Desugared } in
    let this = Ast.Name ("this", Unresolved, desugared_site) in
    let construct = Ast.Name (Class_desugaring.constructor_name parent.name, Unresolved, desugared_site) in
    (Ast.Call { callee = construct; arguments = Ast.Single this :: given; position = site; span = node_span parser after }, { after with receiver = Constructing { made with super_called = true } })

(* A template literal after its head: each `${expression}` and the text
   after it, to the tail. *)
and template_rest parser ~head ~substitution_place : Ast.expression * state =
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

(* A binding pattern: an array or object pattern, or a name to declare or
   a target to assign. *)
and pattern parser mode : Ast.pattern * state =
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
      (Ast.Leaf (target_here after ~tree ~position:site), after)

(* An array pattern after its `[`: items, holes, and a rest last. *)
and array_pattern parser mode : Ast.pattern * state =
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

(* An object pattern after its `{`: properties, and a rest last. *)
and object_pattern parser mode : Ast.pattern * state =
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
          | Name text when is_class_name parser text -> refuse_here state (class_redeclared text)
          | Name text when not (is_reserved text) -> (Ast.Leaf (To_name (text, Unresolved, site)), after_key)
          | _ -> or_fault (refusal_here after_key Colon_expected)
      in
      let default, after_default = default_after after_pattern bound in
      let property : Ast.property_pattern = { key = key; value = { pattern = bound; default } } in
      more (or_fault (after_part after_default "}" "an object pattern")) (property :: properties) ~rest
    end
  in
  more parser [] ~rest:None

and declaration parser binding : Ast.statement * state =
  let declared, after = declarators (next_state parser) binding in
  (Ast.Declare (binding, declared), or_fault (end_of_statement after))

(* A `let` or `const`'s declarators, up to the first that no `,` follows. *)
and declarators parser binding : Ast.declarator list * state =
  let rec more parser declared =
    let site = current_position parser in
    let bound, after_pattern = pattern parser Declaring in
    let declarator, after =
      if is_punct after_pattern "=" then
        let value, after = assignment (next_state after_pattern) in
        ({ Ast.pattern = bound; init = Some (with_pattern_name value bound); position = site }, after)
      else if not (is_leaf bound) then refuse_here after_pattern "SyntaxError: Missing initializer in destructuring declaration"
      else if binding = Ast.Const then refuse_here after_pattern "a `const` without a value"
      else ({ Ast.pattern = bound; init = None; position = site }, after_pattern)
    in
    let declared = declarator :: declared in
    if is_punct after "," then more (next_state after) declared else (List.rev declared, after)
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

(* `for (init; test; update) body`, or a `for ... of` (iteration_rest). *)
and loop_statement parser : Ast.statement * state =
  let functions_before = parser.functions in
  let onward = or_fault (expect_punct (next_state parser) "(") in
  (* The head's `let` or `const`, if it has one. *)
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
        (Ast.Expression value, after)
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
        (Some value, after)
    in
    let closed = or_fault (expect_punct after_update ")") in
    let body, after_body = body_statement (state_inside closed Looping) in
    let after = state_outside ~inner:after_body ~outer:closed in
    let names = or_fault (Scope_layout.scope_names [] ([ init ])) in
    let loop : Ast.for_loop =
      { labels = []; names = names; base = Binding.unminted; init = init; test = test; update = update; body = body;
        captures = capture_since after functions_before }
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
  let capture = after_pattern.functions > parser.functions || capture_since after functions_before in
  let loop : Ast.for_of_loop =
    { labels = []; binding = binding; pattern = bound; names = names; base = Binding.unminted; iterable = iterable;
      body = body; captures = capture; position = site }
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
          (Some value, or_fault (expect_punct after ":"))
        else if is_word state "default" then begin
          if seen_default then refuse_here state "SyntaxError: More than one default clause in switch statement";
          (None, or_fault (expect_punct (next_state state) ":"))
        end
        else refuse_here state ("expected `case`, `default` or `}` in a `switch`, found " ^ token_text (current_token state).kind)
      in
      let statements, after = statements_until after_test ~closes:case_ends ~unended:"a `switch` that never ends (expected `}`)" in
      let case : Ast.case = { test = test; statements = statements } in
      let is_default : bool = Option.is_none test in
      more after ~seen_default:(seen_default || is_default) (case :: cases)
  in
  let cases, closing = more opened ~seen_default:false [] in
  let statements = List.concat_map (fun (case : Ast.case) -> case.statements) cases in
  let scope = Option.map Ast.parsed_scope (or_fault (Scope_layout.statements_scope statements)) in
  let switched : Ast.switch_statement =
    { discriminant = discriminant; cases = cases; scope; captures = capture_since closing functions_before }
  in
  (* A class declared in a case is in scope only inside the switch. *)
  (Ast.Switch switched, { (state_outside ~inner:(next_state closing) ~outer:parser) with classes = parser.classes })

(* `try` with its block, then `catch`, `finally` or both. *)
and try_statement parser : Ast.statement * state =
  let tried, after_block = block (next_state parser) in
  let handler, after_handler =
    if is_word after_block "catch" then
      let clause, after = catch_clause after_block in
      (Some clause, after)
    else (None, after_block)
  in
  let finalizer, after =
    if is_word after_handler "finally" then
      let final_block, after = block (next_state after_handler) in
      (Some final_block, after)
    else (None, after_handler)
  in
  match (handler, finalizer) with
  | None, None -> refuse_here after "SyntaxError: Missing catch or finally after try"
  | _ -> (Ast.Try { block = tried; handler; finalizer }, after)

(* `catch`, with its binding or without, and its block. The binding's names
   may not be declared twice, in the binding or again in the block. *)
and catch_clause parser : Ast.catch_clause * state =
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
    (match body.scope with
     | Some declared -> names |> List.iter (fun name -> if List.mem name declared.names then redeclared name)
     | None -> ());
    let clause : Ast.catch_clause =
      { bound = Some (bound, Ast.parsed_scope names); body = body; captures = capture_since after functions_before; position = site }
    in
    (clause, after)
  end
  else
    let body, after = block onward in
    let clause : Ast.catch_clause =
      { bound = None; body = body; captures = body.captures; position = site }
    in
    (clause, after)

(* A parsed program: its tree, and beside it the class table (F8), each
   top-level statement's start and the count of functions numbered. *)
type parsed_program = { tree : Ast.program; classes : Class_desugaring.class_table; statement_starts : int list; function_count : int }

(* The program: statements to the end, scoped as a block's, each with the
   byte offset of its first token, and the class table its classes filled. *)
let program parser : parsed_program =
  let rec more parser started =
    if is_end parser then (List.rev started, parser)
    else
      let start = (current_token parser).position.offset in
      let each, after = statement parser in
      more after ((start, each) :: started)
  in
  let started, ended = more parser [] in
  let statements = Long_lists.map snd started in
  let names = or_fault (Scope_layout.scope_names [] statements) in
  { tree = { statements = statements; scope = Some (Ast.parsed_scope names); captures = capture_since ended 0 }; classes = ended.class_table;
    statement_starts = Long_lists.map fst started; function_count = ended.next_number }

(* The text's tree before ScopeLayout's slots are resolved, with its class
   table, or the first fault: the lexer's, a class named twice, or the
   parser's. The one place [Fault] is caught. *)
let parsed_program text : (parsed_program, Lexer.fault) result =
  let* tokens = Lexer.tokens text in
  let* class_names = Class_desugaring.declared_class_names tokens in
  match program (start tokens ~class_names) with parsed -> Ok parsed | exception Fault fault -> Error fault

(* The tree alone, for the readers that need no class table. *)
let unresolved_program text : (Ast.program, Lexer.fault) result = Result.map (fun (parsed : parsed_program) -> parsed.tree) (parsed_program text)

