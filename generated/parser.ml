(* Generated from js/roc/Parser.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc
open Try_syntax

type jump = Breaking | Continuing

type pattern_mode = Declaring | Assigning

type naming = Declared | Expressed

type parsed_function = (Ast.function_definition Parser_basics.parsed, Lexer.fault) result

type parameters = { names : Rstr.t Rlist.t; binding : Ast.parameter_binding }

type signature = { name : Rstr.t; parameters : parameters; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1024) *)
at : Lexer.source_position; 
(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 1025) *)
before : int }

type assigning_error = 
(* port-suspect 2 anonymous-union-type: named for the union assigning takes as error (Roc line 1260) *)
Not_assignment | Unsupported of Rstr.t

type assigning = (Ast.assignment_operator, assigning_error) result

type assigned = { tree : Ast.expression; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1297) *)
at : Lexer.source_position }

type level_item = 
(* port-suspect 2 anonymous-record-type: named for the record each item of Level is (Roc line 1399) *)
{ punct : Rstr.t; operator : Ast.binary_operator }

type level = level_item Rlist.t

type operand = (Parser_basics.state -> Parser_basics.parsed_expression)

type closing = { close : Rstr.t; what : Rstr.t }

type operand_spelled_argument = 
(* port-suspect 2 anonymous-record-type: named for the record operand_spelled takes as argument (Roc line 1564) *)
{ 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1564) *)
at : Parser_basics.state; operand : Ast.expression }

type template_rest_argument = 
(* port-suspect 2 anonymous-record-type: named for the record template_rest takes as argument (Roc line 1883) *)
{ head : Rstr.t; opens : Lexer.source_position }

type loop_statement_bound_unbound = 
(* port-suspect 2 anonymous-union-type: named for the union loop_statement builds (Roc line 235) *)
Bound of Ast.binding | Unbound

type jump_label_label = 
(* port-suspect 2 anonymous-union-type: named for the union in jump_label's field label (Roc line 537) *)
Named of Rstr.t | Unlabelled

type jump_label = 
(* port-suspect 2 anonymous-record-type: named for the record jump builds; it has the field types of ParserBasics.Parsed(a) under other names (Roc line 537) *)
{ 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 537) *)
after : Parser_basics.state; label : jump_label_label }

type jump_allowed_refused = 
(* port-suspect 2 anonymous-union-type: named for the union jump builds (Roc line 545) *)
Allowed | Refused of Rstr.t

type unary_no_operator_operator_prefixed = 
(* port-suspect 2 anonymous-union-type: named for the union unary builds (Roc line 1590) *)
No_operator | Operator of Ast.unary_operator | Prefixed of Ast.step

type postfix_no_step_stepped = 
(* port-suspect 2 anonymous-union-type: named for the union postfix builds (Roc line 1619) *)
No_step | Stepped of Ast.step

let assignment_operator (kind : Lexer.token_kind) : assigning =
(match kind with
| Lexer.Punct ("=") -> (Ok (Ast.Set))
| Lexer.Punct ("+=") -> (Ok (Ast.Combine (Ast.Add)))
| Lexer.Punct ("-=") -> (Ok (Ast.Combine (Ast.Subtract)))
| Lexer.Punct ("*=") -> (Ok (Ast.Combine (Ast.Multiply)))
| Lexer.Punct ("/=") -> (Ok (Ast.Combine (Ast.Divide)))
| Lexer.Punct ("%=") -> (Ok (Ast.Combine (Ast.Remainder)))
| Lexer.Punct ("**=") -> (Ok (Ast.Combine (Ast.Power)))
| Lexer.Punct ("<<=") -> (Ok (Ast.Combine (Ast.Shift_left)))
| Lexer.Punct (">>=") -> (Ok (Ast.Combine (Ast.Shift_right)))
| Lexer.Punct (">>>=") -> (Ok (Ast.Combine (Ast.Shift_right_unsigned)))
| Lexer.Punct ("&=") -> (Ok (Ast.Combine (Ast.Bit_and)))
| Lexer.Punct ("|=") -> (Ok (Ast.Combine (Ast.Bit_or)))
| Lexer.Punct ("^=") -> (Ok (Ast.Combine (Ast.Bit_exclusive_or)))
| Lexer.Punct ("&&=") -> (Ok (Ast.Logically (Ast.And)))
| Lexer.Punct ("||=") -> (Ok (Ast.Logically (Ast.Or)))
| Lexer.Punct ("??=") -> (Ok (Ast.Logically (Ast.Nullish)))
| _ -> (Error (Not_assignment)))

let binary_level (parser : Parser_basics.state) (level : level) (next : operand) : Parser_basics.parsed_expression =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 1407) *)
let exception Early_return of Parser_basics.parsed_expression in
try
begin
let first = (match (next (parser)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let state = ref ((first : _ Parser_basics.parsed).parser) in
let built = ref ((first : _ Parser_basics.parsed).value) in
let more = ref (true) in
while !more do
begin
let current = (Parser_basics.current_token (!state)) in
(match (Rlist.find_first (level) ((fun matched ->
(Equality.token_kind_is_eq ((current : Lexer.token).kind) (Lexer.Punct ((matched).punct)))))) with
| Ok (matched) -> (begin
let parsed = (match (next ((Parser_basics.next_state (!state)))) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
built := Ast.Binary ((matched).operator, !built, (parsed : _ Parser_basics.parsed).value, (Parser_basics.position_of_token (current)));
state := (parsed : _ Parser_basics.parsed).parser;
()
end)
| Error (No_match) -> (begin
more := false;
()
end))
end
done;
Ok (({ parser = !state; value = !built } : _ Parser_basics.parsed))
end
with Early_return value -> value

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; suggested: operand_spelled ~at ~operand (Roc line 1565) *)
let operand_spelled (({ at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1565) *)
at; operand = operand; _ } : operand_spelled_argument) : operand_spelled_argument) : (unit, Lexer.fault) result =
begin
let is_literal = (match operand with
| Ast.Number (_, _) -> (true)
| Ast.Unary (Ast.Negate, Ast.Number (_, _), _) -> (true)
| _ -> (false)) in
let state = (at) in
let rec loop_1 state =
(if (((Parser_basics.is_punct (state) ("("))) || ((Parser_basics.is_punct (state) ("-")))) then (begin
let state = (Parser_basics.next_state (state)) in
(loop_1 (state))
end)
else ((match ((Parser_basics.current_token (state)) : Lexer.token).kind with
| Lexer.Number (number, Lexer.Decimal) when ((is_literal) && ((F64.is_eq ((F64.div_floor_by (number) (1.0))) (number)))) -> (begin
let whole = (Number_text.text_for (number)) in
let asked = "`**` takes a whole number spelled as an integer" in
let why = ((asked) ^ ": write `" ^ (whole) ^ "`, with no decimal point or exponent") in
Error ((Parser_basics.fault_here (state) (why)))
end)
| _ -> (Ok (())))))
in
loop_1 state
end

let target_of (tree : Ast.expression) (site : Lexer.source_position) : (Ast.target, Lexer.fault) result =
(match tree with
| Ast.Name (text, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1285) *)
at) -> (Ok (Ast.To_name (text, slot, at)))
| Ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1286) *)
object_, key, _) -> (Ok (Ast.To_member (object_, key)))
| Ast.Index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1287) *)
object_, key, _) -> (Ok (Ast.To_index (object_, key)))
| Ast.Array_lit (_, _) -> (Error ((Parser_basics.fault_at (site) ("unsupported: destructuring"))))
| Ast.Object_lit (_) -> (Error ((Parser_basics.fault_at (site) ("unsupported: destructuring"))))
| Ast.Chain (_) -> (Error ((Parser_basics.fault_at (site) ("SyntaxError: Invalid left-hand side in assignment"))))
| _ -> (Error ((Parser_basics.fault_at (site) ("this can't be assigned to")))))

(* port-suspect 2 record-as-named-arguments: 4 callers, every one a literal; reads every field; suggested: target_here parser ~tree ~at (Roc line 1302) *)
let target_here (parser : Parser_basics.state) (({ tree = tree; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1302) *)
at; _ } : assigned) : assigned) : (Ast.target, Lexer.fault) result =
begin
let* tried_1 = (target_of (tree) (at)) in
let target = tried_1 in
let refused = (fun refusal ->
Error ((Parser_basics.fault_at (at) ((Class_desugaring.class_refusal (refusal)))))) in
(match target with
| Ast.To_name (text, _, _) -> (begin
(if (Rstr.is_eq (text) ("this")) then (begin
Error ((Parser_basics.fault_at (at) ("SyntaxError: Invalid left-hand side in assignment")))
end)
else ((if (Rlist.contains ~eq:Rstr.is_eq ((parser : Parser_basics.state).class_names) (text)) then (begin
(refused (Class_desugaring.Assigns_class (text)))
end)
else ((if (Rlist.contains ~eq:U8.is_eq ((Rstr.to_utf8 (text))) (46 (* '.' *))) then (begin
(refused (Class_desugaring.Assigns_static))
end)
else (begin
Ok (target)
end))))))
end)
| _ -> (Ok (target)))
end

let desugared_functions : int = 2

let jump (parser : Parser_basics.state) (jumping : jump) : (Ast.statement Parser_basics.parsed, Lexer.fault) result =
begin
let onward = (Parser_basics.next_state (parser)) in
let name_found = (Parser_basics.current_token (onward)) in
let ({ label = label; after = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 536) *)
after; _ } : jump_label) = (match (name_found : Lexer.token).kind with
| Lexer.Name (text) when (((Equality.break_is_eq ((name_found : Lexer.token).before) (Lexer.Same_line))) && ((not ((Parser_basics.is_reserved (text)))))) -> ((let evaluated_1 = Named (text) in
let evaluated_2 = (Parser_basics.next_state (onward)) in
({ label = evaluated_1; after = evaluated_2 } : jump_label)))
| _ -> (({ label = Unlabelled; after = onward } : jump_label))) in
let enclosing = (parser : Parser_basics.state).enclosing in
let refusal = (match (jumping, label) with
| (Breaking, Unlabelled) when (((not ((Rlist.contains ~eq:Parser_basics.enclosure_is_eq (enclosing) (Parser_basics.Looping))))) && ((not ((Rlist.contains ~eq:Parser_basics.enclosure_is_eq (enclosing) (Parser_basics.Switching)))))) -> (Refused ("SyntaxError: Illegal break statement"))
| (Continuing, Unlabelled) when (not ((Rlist.contains ~eq:Parser_basics.enclosure_is_eq (enclosing) (Parser_basics.Looping)))) -> (Refused ("SyntaxError: Illegal continue statement: no surrounding iteration statement"))
| (Continuing, Named (name)) when (Rlist.contains ~eq:Parser_basics.enclosure_is_eq (enclosing) (Parser_basics.Block_label (name))) -> (Refused (("SyntaxError: Illegal continue statement: '" ^ (name) ^ "' does not denote an iteration statement")))
| (_, Named (name)) when (((not ((Rlist.contains ~eq:Parser_basics.enclosure_is_eq (enclosing) (Parser_basics.Loop_label (name)))))) && ((not ((Rlist.contains ~eq:Parser_basics.enclosure_is_eq (enclosing) (Parser_basics.Block_label (name))))))) -> (Refused (("SyntaxError: Undefined label '" ^ (name) ^ "'")))
| _ -> (Allowed)) in
(match refusal with
| Refused (why) -> (Error ((Parser_basics.fault_here (parser) (why))))
| Allowed -> (begin
let* tried_1 = (Parser_basics.end_of_statement (after)) in
let ended = tried_1 in
let numbered = (match label with
| Unlabelled -> (Ast.Unlabelled)
| Named (name) -> (Ast.Named ((Parser_basics.label_number (enclosing) (name))))) in
let jumped = (match jumping with
| Breaking -> (Ast.Break (numbered))
| Continuing -> (Ast.Continue (numbered))) in
Ok (({ parser = ended; value = jumped } : _ Parser_basics.parsed))
end))
end

(* port-suspect 4 long-function: 118 lines (Roc line 73) *)
let rec statement (parser : Parser_basics.state) : (Ast.statement Parser_basics.parsed, Lexer.fault) result =
begin
(if (Parser_basics.is_word (parser) ("class")) then (begin
(class_declaration (parser))
end)
else (let* tried_1 = (Parser_basics.refuse_unsupported_word (parser)) in
tried_1;
let current = (Parser_basics.current_token (parser)) in
(match (current : Lexer.token).kind with
| Lexer.Punct ("{") -> (begin
let* tried_2 = (block (parser)) in
let parsed = tried_2 in
Ok (({ parser = (parsed : _ Parser_basics.parsed).parser; value = Ast.Block_statement ((parsed : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end)
| Lexer.Punct (";") -> (Ok (({ parser = (Parser_basics.next_state (parser)); value = Ast.Empty } : _ Parser_basics.parsed)))
| Lexer.Name ("let") -> ((declaration (parser) (Ast.Let)))
| Lexer.Name ("const") -> ((declaration (parser) (Ast.Const)))
| Lexer.Name ("function") -> (begin
let* tried_3 = (let evaluated_1 = (Parser_basics.next_state (parser)) in
let evaluated_2 = (Parser_basics.position_of_token (current)) in
(function_rest (evaluated_1) (evaluated_2) (Declared))) in
let parsed = tried_3 in
Ok (({ parser = (parsed : _ Parser_basics.parsed).parser; value = Ast.Function_declaration ((parsed : _ Parser_basics.parsed).value, Ast.Unresolved) } : _ Parser_basics.parsed))
end)
| Lexer.Name ("if") -> ((if_statement (parser)))
| Lexer.Name ("while") -> (begin
let* tried_4 = (Parser_basics.expect_punct ((Parser_basics.next_state (parser))) ("(")) in
let onward = tried_4 in
let* tried_5 = (expression (onward)) in
let test = tried_5 in
let* tried_6 = (Parser_basics.expect_punct ((test : _ Parser_basics.parsed).parser) (")")) in
let closed = tried_6 in
let* tried_7 = (body_statement ((Parser_basics.state_inside (closed) (Parser_basics.Looping)))) in
let body = tried_7 in
Ok ((let evaluated_1 = (Parser_basics.state_outside ((body : _ Parser_basics.parsed).parser) (parser)) in
let evaluated_2 = (Ast.While { while_test = (test : _ Parser_basics.parsed).value; while_body = (body : _ Parser_basics.parsed).value; while_order = Ast.Test_first; while_labels = Rlist.empty }) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed)))
end)
| Lexer.Name ("do") -> (begin
let* tried_8 = (body_statement ((Parser_basics.state_inside ((Parser_basics.next_state (parser))) (Parser_basics.Looping)))) in
let body = tried_8 in
(if (not ((Parser_basics.is_word ((body : _ Parser_basics.parsed).parser) ("while")))) then (begin
Error ((Parser_basics.fault_here ((body : _ Parser_basics.parsed).parser) ("expected `while` after a `do` loop's body")))
end)
else (let* tried_9 = (Parser_basics.expect_punct ((Parser_basics.next_state ((Parser_basics.state_outside ((body : _ Parser_basics.parsed).parser) (parser))))) ("(")) in
let onward = tried_9 in
let* tried_10 = (expression (onward)) in
let test = tried_10 in
let* tried_11 = (Parser_basics.expect_punct ((test : _ Parser_basics.parsed).parser) (")")) in
let closed = tried_11 in
let ended = (if (Parser_basics.is_punct (closed) (";")) then (begin
(Parser_basics.next_state (closed))
end)
else (begin
closed
end)) in
Ok (({ parser = ended; value = (Ast.While { while_test = (test : _ Parser_basics.parsed).value; while_body = (body : _ Parser_basics.parsed).value; while_order = Ast.Test_after; while_labels = Rlist.empty }) } : _ Parser_basics.parsed))))
end)
| Lexer.Name (text) when (((let evaluated_1 = ((Parser_basics.next_token (parser)) : Lexer.token).kind in
let evaluated_2 = Lexer.Punct (":") in
(Equality.token_kind_is_eq (evaluated_1) (evaluated_2)))) && ((not ((Parser_basics.is_reserved (text)))))) -> (begin
(labelled_statement (parser) (text))
end)
| Lexer.Name ("for") -> ((loop_statement (parser)))
| Lexer.Name ("return") -> (begin
let onward = (Parser_basics.next_state (parser)) in
let next_token = (Parser_basics.current_token (onward)) in
(if (((Parser_basics.is_punct (onward) (";"))) || ((((Parser_basics.is_punct (onward) ("}"))) || ((((Equality.token_kind_is_eq ((next_token : Lexer.token).kind) (Lexer.End))) || ((Equality.break_is_eq ((next_token : Lexer.token).before) (Lexer.New_line)))))))) then (begin
let* tried_12 = (Parser_basics.end_of_statement (onward)) in
let ended = tried_12 in
Ok (({ parser = ended; value = Ast.Return (Ast.Undefined) } : _ Parser_basics.parsed))
end)
else (begin
let* tried_13 = (expression (onward)) in
let parsed_expression = tried_13 in
let* tried_14 = (Parser_basics.end_of_statement ((parsed_expression : _ Parser_basics.parsed).parser)) in
let ended = tried_14 in
Ok (({ parser = ended; value = Ast.Return ((parsed_expression : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end))
end)
| Lexer.Name ("try") -> ((try_statement (parser)))
| Lexer.Name ("switch") -> ((switch_statement (parser)))
| Lexer.Name ("throw") -> (begin
let onward = (Parser_basics.next_state (parser)) in
(if (Equality.break_is_eq (((Parser_basics.current_token (onward)) : Lexer.token).before) (Lexer.New_line)) then (begin
Error ((Parser_basics.fault_here (onward) ("SyntaxError: Illegal newline after throw")))
end)
else (begin
let* tried_15 = (expression (onward)) in
let parsed_expression = tried_15 in
let* tried_16 = (Parser_basics.end_of_statement ((parsed_expression : _ Parser_basics.parsed).parser)) in
let ended = tried_16 in
Ok (({ parser = ended; value = Ast.Throw ((parsed_expression : _ Parser_basics.parsed).value, (Parser_basics.position_of_token (current))) } : _ Parser_basics.parsed))
end))
end)
| Lexer.Name ("break") -> ((jump (parser) (Breaking)))
| Lexer.Name ("continue") -> ((jump (parser) (Continuing)))
| _ -> (begin
let* tried_17 = (expression (parser)) in
let parsed_expression = tried_17 in
let* tried_18 = (Parser_basics.end_of_statement ((parsed_expression : _ Parser_basics.parsed).parser)) in
let onward = tried_18 in
Ok (({ parser = onward; value = Ast.Expression ((parsed_expression : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end))))
end

and block (parser : Parser_basics.state) : (Ast.block Parser_basics.parsed, Lexer.fault) result =
begin

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 570) *)
let before = (parser : Parser_basics.state).functions in
let* tried_1 = (Parser_basics.expect_punct (parser) ("{")) in
let state = (tried_1) in
let statements = (Rlist.empty) in
let rec loop_1 state statements =
(if (not ((Parser_basics.is_punct (state) ("}")))) then (begin
(if (Parser_basics.is_end (state)) then (begin
Error ((Parser_basics.fault_here (state) ("a block that never ends (expected `}`)")))
end)
else (let* tried_2 = (statement (state)) in
let parsed = tried_2 in
let state = (parsed : _ Parser_basics.parsed).parser in
let statements = (Rlist.append (statements) ((parsed : _ Parser_basics.parsed).value)) in
(loop_1 (state) (statements))))
end)
else (let* tried_3 = (Scope_layout.scoping_of (statements)) in
Ok ((let evaluated_1 = (Parser_basics.next_state (state)) in
let evaluated_2 = (let evaluated_2 = tried_3 in
let evaluated_3 = (Parser_basics.capture_since (state) (before)) in
({ block_statements = statements; block_scoping = evaluated_2; block_capture = evaluated_3 } : Ast.block)) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed)))))
in
loop_1 state statements
end

and body_statement (parser : Parser_basics.state) : (Ast.statement Parser_basics.parsed, Lexer.fault) result =
(if (Rlist.any ((Rlist.of_list [ "let"; "const"; "class" ])) ((fun word ->
(Parser_basics.is_word (parser) (word))))) then (begin
Error ((Parser_basics.fault_here (parser) ("SyntaxError: Lexical declaration cannot appear in a single-statement context")))
end)
else ((if (Parser_basics.is_word (parser) ("function")) then (begin
Error ((Parser_basics.fault_here (parser) ("unsupported: a function declared as the lone body of `if`, `while` or `for` (put it in a block)")))
end)
else (begin
(statement (parser))
end))))

and class_declaration (parser : Parser_basics.state) : (Ast.statement Parser_basics.parsed, Lexer.fault) result =
begin
let site = (Parser_basics.current_position (parser)) in
let named = (Parser_basics.next_state (parser)) in
let* tried_1 = (match ((Parser_basics.current_token (named)) : Lexer.token).kind with
| Lexer.Name (text) when (not ((Parser_basics.is_reserved (text)))) -> (Ok (text))
| other -> (begin
let found = (Parser_basics.token_text (other)) in
Error ((Parser_basics.fault_here (named) (("expected a class's name, found " ^ (found)))))
end)) in
let name = tried_1 in
let* tried_2 = (Class_desugaring.class_parent ((Parser_basics.next_state (named)))) in
let heading = tried_2 in
let* tried_3 = (Parser_basics.expect_punct ((heading : _ Parser_basics.parsed).parser) ("{")) in
let opened = tried_3 in
let* tried_4 = (class_body (opened) ((heading : _ Parser_basics.parsed).value)) in
let body = tried_4 in
let* tried_5 = (Class_desugaring.class_desugared (({ name = name; parent = (heading : _ Parser_basics.parsed).value; body = (body : _ Parser_basics.parsed).value; at = site } : Class_desugaring.class_declaration))) in
let desugared = tried_5 in
Ok ((let evaluated_1 = (let evaluated_2 = (U64.plus (((body : _ Parser_basics.parsed).parser : Parser_basics.state).functions) (desugared_functions)) in
let evaluated_3 = (Rlist.append (((body : _ Parser_basics.parsed).parser : Parser_basics.state).classes) ((desugared : Class_desugaring.class_desugared).parsed_class)) in
({ ((body : _ Parser_basics.parsed).parser) with functions = evaluated_2; classes = evaluated_3 } : Parser_basics.state)) in
let evaluated_2 = Ast.Declare (Ast.Let, (desugared : Class_desugaring.class_desugared).declarators) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed)))
end

(* port-suspect 4 long-function: 87 lines (Roc line 860) *)
and class_body (parser : Parser_basics.state) (parent : Parser_basics.parent) : (Class_desugaring.class_body Parser_basics.parsed, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 860) *)
let exception Early_return of (Class_desugaring.class_body Parser_basics.parsed, Lexer.fault) result in
try
begin
let state = ref (parser) in
let constructor = ref (Class_desugaring.Default) in
let methods = ref (Rlist.empty) in
let statics = ref (Rlist.empty) in
let supers = ref (Rlist.empty) in
while (not ((Parser_basics.is_punct (!state) ("}")))) do
begin
(if (Parser_basics.is_end (!state)) then (begin
raise (Early_return ((Class_desugaring.class_refused (!state) (Class_desugaring.Never_ends))))
end));
(if (Parser_basics.is_punct (!state) (";")) then (begin
state := (Parser_basics.next_state (!state));
()
end)
else (begin
let named_static = (let evaluated_1 = ((Parser_basics.next_token (!state)) : Lexer.token).kind in
let evaluated_2 = Lexer.Punct ("(") in
(Equality.token_kind_is_eq (evaluated_1) (evaluated_2))) in
let is_static = (((Parser_basics.is_word (!state) ("static"))) && ((not (named_static)))) in
let key_at = (if is_static then (begin
(Parser_basics.next_state (!state))
end)
else (begin
!state
end)) in
let key = (match (Class_desugaring.method_key (key_at)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let refuse = (fun refusal ->
(Class_desugaring.class_refused (key_at) (refusal))) in
let code = ({ parent = parent; this_uses = 0; super_calls = 0; supers = Rlist.empty } : Parser_basics.class_code) in
let receiver = (if is_static then (begin
Parser_basics.In_static
end)
else ((if (Rstr.is_eq (key) ("constructor")) then (begin
Parser_basics.Constructing (code)
end)
else (begin
Parser_basics.In_method (code)
end)))) in
let member_site = (Parser_basics.current_position (key_at)) in
let after_key = (Parser_basics.next_state (key_at)) in
let parameters = (match (parameter_list (({ (after_key) with receiver = receiver } : Parser_basics.state))) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let definition = (match (function_body ((parameters : _ Parser_basics.parsed).parser) (({ name = key; parameters = (parameters : _ Parser_basics.parsed).value; at = member_site; before = (after_key : Parser_basics.state).functions } : signature))) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let written = (definition : _ Parser_basics.parsed).value in
let ended = ((definition : _ Parser_basics.parsed).parser : Parser_basics.state).receiver in
state := ({ ((definition : _ Parser_basics.parsed).parser) with receiver = (parser : Parser_basics.state).receiver } : Parser_basics.state);
(match ended with
| Parser_basics.Constructing (made) -> (begin
(match !constructor with
| Class_desugaring.Written (_) -> ((raise (Early_return ((refuse (Class_desugaring.Two_constructors))))))
| Class_desugaring.Default -> (()));
(match (Class_desugaring.constructor_checked (({ definition = written; made = made; at = key_at } : Class_desugaring.constructor_check))) with Ok value -> value | Error error -> raise (Early_return (Error error)));
constructor := Class_desugaring.Written (written);
()
end)
| Parser_basics.In_method (made) -> (begin
supers := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 924) *)
(Rlist.concat (!supers) ((made : Parser_basics.class_code).supers));
methods := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 925) *)
(Rlist.append (!methods) (written));
()
end)
| Parser_basics.In_static -> (begin
(if (Rlist.any (!statics) ((fun each ->
(Rstr.is_eq ((each : Ast.function_definition).function_name) (key))))) then (begin
raise (Early_return ((refuse (Class_desugaring.Two_statics (key)))))
end));
statics := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 931) *)
(Rlist.append (!statics) (written));
()
end)
| Parser_basics.No_receiver -> ((Crash.crash "Parser.class_body: a member has its class's receiver")))
end))
end
done;
Ok (({ parser = (Parser_basics.next_state (!state)); value = ({ constructor = !constructor; methods = !methods; statics = !statics; supers = !supers } : Class_desugaring.class_body) } : _ Parser_basics.parsed))
end
with Early_return value -> value

and function_body (parser : Parser_basics.state) (signature : signature) : parsed_function =
begin
let ({ name = name; parameters = parameters; at = site; before = 
(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 1172) *)
before; _ } : signature) = signature in
let* tried_1 = (block (({ (parser) with enclosing = Rlist.empty } : Parser_basics.state))) in
let parsed_block = tried_1 in
let* tried_2 = (Scope_layout.scope_names ((parameters).names) (((parsed_block : _ Parser_basics.parsed).value : Ast.block).block_statements)) in
let definition = (let evaluated_4 = tried_2 in
let evaluated_6 = (Parser_basics.capture_since ((parsed_block : _ Parser_basics.parsed).parser) (before)) in
({ function_name = name; function_parameters = (parameters).names; function_binding = (parameters).binding; function_names = evaluated_4; function_statements = ((parsed_block : _ Parser_basics.parsed).value : Ast.block).block_statements; function_capture = evaluated_6; function_form = Ast.Ordinary; function_position = site } : Ast.function_definition)) in
Ok (({ parser = ({ ((parsed_block : _ Parser_basics.parsed).parser) with functions = (U64.plus (((parsed_block : _ Parser_basics.parsed).parser : Parser_basics.state).functions) (1)); enclosing = (parser : Parser_basics.state).enclosing } : Parser_basics.state); value = definition } : _ Parser_basics.parsed))
end

(* port-suspect 4 long-function: 56 lines (Roc line 1113) *)
and parameter_list (parser : Parser_basics.state) : (parameters Parser_basics.parsed, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 1113) *)
let exception Early_return of (parameters Parser_basics.parsed, Lexer.fault) result in
try
begin
let state = ref ((match (Parser_basics.expect_punct (parser) ("(")) with Ok value -> value | Error error -> raise (Early_return (Error error)))) in
let items = ref (Rlist.empty) in
let names = ref (Rlist.empty) in
let rest = ref (Ast.No_rest) in
let plain = ref (true) in
while (not ((Parser_basics.is_punct (!state) (")")))) do
begin
let start = !state in
let rests = (Parser_basics.is_punct (!state) ("...")) in
let bound = (if rests then (begin
(match (pattern ((Parser_basics.next_state (!state))) (Declaring)) with Ok value -> value | Error error -> raise (Early_return (Error error)))
end)
else (begin
(match (pattern (!state) (Declaring)) with Ok value -> value | Error error -> raise (Early_return (Error error)))
end)) in
Rlist.iter ((Ast.pattern_names ((bound : _ Parser_basics.parsed).value))) (fun name ->
begin
(if (Rlist.contains ~eq:Rstr.is_eq (!names) (name)) then (begin
raise (Early_return (Error ((Parser_basics.fault_here (start) (("unsupported: two parameters named `" ^ (name) ^ "`"))))))
end));
names := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1136) *)
(Rlist.append (!names) (name));
()
end);
(if rests then (begin
(if (not ((Parser_basics.is_punct ((bound : _ Parser_basics.parsed).parser) (")")))) then (begin
raise (Early_return (Error ((Parser_basics.fault_here ((bound : _ Parser_basics.parsed).parser) ("SyntaxError: Rest parameter must be last formal parameter")))))
end));
rest := Ast.Rest_of ((bound : _ Parser_basics.parsed).value);
plain := false;
state := (bound : _ Parser_basics.parsed).parser;
()
end)
else (begin
let defaulted = (match (default_after ((bound : _ Parser_basics.parsed).parser) ((bound : _ Parser_basics.parsed).value)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
(match ((bound : _ Parser_basics.parsed).value, (defaulted : _ Parser_basics.parsed).value) with
| (Ast.Leaf (_), Ast.No_default) -> (())
| _ -> (begin
plain := false;
()
end));
items := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1158) *)
(Rlist.append (!items) (({ parameter_pattern = (bound : _ Parser_basics.parsed).value; parameter_default = (defaulted : _ Parser_basics.parsed).value } : Ast.parameter)));
state := (match (Parser_basics.after_part ((defaulted : _ Parser_basics.parsed).parser) (")") ("the parameters")) with Ok value -> value | Error error -> raise (Early_return (Error error)));
()
end))
end
done;
let binding = (if !plain then (begin
Ast.Plain
end)
else (begin
(Ast.Patterned { items = !items; rest = !rest })
end)) in
Ok (({ parser = (Parser_basics.next_state (!state)); value = ({ names = !names; binding = binding } : parameters) } : _ Parser_basics.parsed))
end
with Early_return value -> value

and default_after (parser : Parser_basics.state) (bound : Ast.pattern) : (Ast.default Parser_basics.parsed, Lexer.fault) result =
(if (Parser_basics.is_punct (parser) ("=")) then (begin
let* tried_1 = (assignment ((Parser_basics.next_state (parser)))) in
let parsed = tried_1 in
Ok (({ parser = (parsed : _ Parser_basics.parsed).parser; value = Ast.Defaulted ((Scope_layout.named_for ((parsed : _ Parser_basics.parsed).value) (bound))) } : _ Parser_basics.parsed))
end)
else (begin
Ok (({ parser = parser; value = Ast.No_default } : _ Parser_basics.parsed))
end))

and assignment (parser : Parser_basics.state) : Parser_basics.parsed_expression =
(if (Parser_basics.is_arrow_start (parser)) then (begin
(arrow (parser))
end)
else ((if (Parser_basics.is_pattern_assignment (parser)) then (begin
let site = (Parser_basics.current_position (parser)) in
let* tried_1 = (pattern (parser) (Assigning)) in
let bound = tried_1 in
let* tried_2 = (Parser_basics.expect_punct ((bound : _ Parser_basics.parsed).parser) ("=")) in
let onward = tried_2 in
let* tried_3 = (assignment (onward)) in
let right = tried_3 in
Ok (({ parser = (right : _ Parser_basics.parsed).parser; value = Ast.Destructure ((bound : _ Parser_basics.parsed).value, (right : _ Parser_basics.parsed).value, site) } : _ Parser_basics.parsed))
end)
else (begin
let site = (Parser_basics.current_position (parser)) in
let* tried_4 = (conditional (parser)) in
let left = tried_4 in
(match (assignment_operator (((Parser_basics.current_token ((left : _ Parser_basics.parsed).parser)) : Lexer.token).kind)) with
| Ok (operator) -> (begin
let* tried_5 = (target_here ((left : _ Parser_basics.parsed).parser) (({ tree = (left : _ Parser_basics.parsed).value; at = site } : assigned))) in
let target = tried_5 in
let* tried_6 = (assignment ((Parser_basics.next_state ((left : _ Parser_basics.parsed).parser)))) in
let right = tried_6 in
let value = (match target with
| Ast.To_name (text, _, _) -> ((Scope_layout.with_name_given ((right : _ Parser_basics.parsed).value) (text)))
| _ -> ((right : _ Parser_basics.parsed).value)) in
Ok (({ parser = (right : _ Parser_basics.parsed).parser; value = Ast.Assign (target, operator, value, site) } : _ Parser_basics.parsed))
end)
| Error (Unsupported (why)) -> (Error ((Parser_basics.fault_here ((left : _ Parser_basics.parsed).parser) (why))))
| Error (Not_assignment) -> (Ok (left)))
end))))

(* port-suspect 4 long-function: 46 lines (Roc line 1196) *)
and arrow (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let site = (Parser_basics.current_position (parser)) in

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 1198) *)
let before = (parser : Parser_basics.state).functions in
let* tried_2 = (match ((Parser_basics.current_token (parser)) : Lexer.token).kind with
| Lexer.Name (_) -> (begin
let* tried_1 = (Parser_basics.name_here (parser) ("a parameter's name")) in
let name_found = tried_1 in
Ok (({ parser = (name_found : _ Parser_basics.parsed).parser; value = ({ names = (Rlist.of_list [ (name_found : _ Parser_basics.parsed).value ]); binding = Ast.Plain } : parameters) } : _ Parser_basics.parsed))
end)
| _ -> ((parameter_list (parser)))) in
let parameters = tried_2 in
let* tried_3 = (Parser_basics.expect_punct ((parameters : _ Parser_basics.parsed).parser) ("=>")) in
let onward = tried_3 in
(if (Parser_basics.is_punct (onward) ("{")) then (begin
let* tried_4 = (function_body (onward) (({ name = ""; parameters = (parameters : _ Parser_basics.parsed).value; at = site; before = before } : signature))) in
let definition = tried_4 in
Ok (({ parser = (definition : _ Parser_basics.parsed).parser; value = Ast.Function ((definition : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end)
else (begin
let* tried_5 = (assignment (onward)) in
let parsed_expression = tried_5 in
let definition = (let evaluated_5 = (Rlist.of_list [ Ast.Return ((parsed_expression : _ Parser_basics.parsed).value) ]) in
let evaluated_6 = (Parser_basics.capture_since ((parsed_expression : _ Parser_basics.parsed).parser) (before)) in
({ function_name = ""; function_parameters = ((parameters : _ Parser_basics.parsed).value).names; function_binding = ((parameters : _ Parser_basics.parsed).value).binding; function_names = ((parameters : _ Parser_basics.parsed).value).names; function_statements = evaluated_5; function_capture = evaluated_6; function_form = Ast.Ordinary; function_position = site } : Ast.function_definition)) in
Ok ((let evaluated_1 = ({ ((parsed_expression : _ Parser_basics.parsed).parser) with functions = (U64.plus (((parsed_expression : _ Parser_basics.parsed).parser : Parser_basics.state).functions) (1)) } : Parser_basics.state) in
let evaluated_2 = Ast.Function (definition) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed)))
end))
end

and conditional (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let* tried_1 = (logical_or (parser)) in
let test = tried_1 in
(if (Parser_basics.is_punct ((test : _ Parser_basics.parsed).parser) ("?")) then (begin
let* tried_2 = (assignment ((Parser_basics.next_state ((test : _ Parser_basics.parsed).parser)))) in
let yes = tried_2 in
let* tried_3 = (Parser_basics.expect_punct ((yes : _ Parser_basics.parsed).parser) (":")) in
let onward = tried_3 in
let* tried_4 = (assignment (onward)) in
let no = tried_4 in
Ok (({ parser = (no : _ Parser_basics.parsed).parser; value = Ast.Conditional ((test : _ Parser_basics.parsed).value, (yes : _ Parser_basics.parsed).value, (no : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end)
else (begin
Ok (test)
end))
end

and logical_or (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let* tried_1 = (logical_and (parser)) in
let first = tried_1 in
let state = ((first : _ Parser_basics.parsed).parser) in
let built = ((first : _ Parser_basics.parsed).value) in
let rec loop_1 built state =
(if (((Parser_basics.is_punct (state) ("||"))) || ((Parser_basics.is_punct (state) ("??")))) then (begin
let operator = (if (Parser_basics.is_punct (state) ("||")) then (begin
Ast.Or
end)
else (begin
Ast.Nullish
end)) in
let* tried_2 = (logical_and ((Parser_basics.next_state (state)))) in
let parsed = tried_2 in
let built = Ast.Logical (operator, built, (parsed : _ Parser_basics.parsed).value) in
let state = (parsed : _ Parser_basics.parsed).parser in
(loop_1 (built) (state))
end)
else (Ok (({ parser = state; value = built } : _ Parser_basics.parsed))))
in
loop_1 built state
end

and logical_and (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let* tried_1 = (bitwise_or (parser)) in
let first = tried_1 in
let state = ((first : _ Parser_basics.parsed).parser) in
let built = ((first : _ Parser_basics.parsed).value) in
let rec loop_1 built state =
(if (Parser_basics.is_punct (state) ("&&")) then (begin
let* tried_2 = (bitwise_or ((Parser_basics.next_state (state)))) in
let parsed = tried_2 in
let built = Ast.Logical (Ast.And, built, (parsed : _ Parser_basics.parsed).value) in
let state = (parsed : _ Parser_basics.parsed).parser in
(loop_1 (built) (state))
end)
else (Ok (({ parser = state; value = built } : _ Parser_basics.parsed))))
in
loop_1 built state
end

and bitwise_or (parser : Parser_basics.state) : Parser_basics.parsed_expression =
(binary_level (parser) ((Rlist.of_list [ ({ punct = "|"; operator = Ast.Bit_or } : level_item) ])) (bitwise_exclusive_or))

and bitwise_exclusive_or (parser : Parser_basics.state) : Parser_basics.parsed_expression =
(binary_level (parser) ((Rlist.of_list [ ({ punct = "^"; operator = Ast.Bit_exclusive_or } : level_item) ])) (bitwise_and))

and bitwise_and (parser : Parser_basics.state) : Parser_basics.parsed_expression =
(binary_level (parser) ((Rlist.of_list [ ({ punct = "&"; operator = Ast.Bit_and } : level_item) ])) (equality))

and equality (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let* tried_1 = (binary_level (parser) ((Rlist.of_list [ ({ punct = "==="; operator = Ast.Strict_equal } : level_item); ({ punct = "!=="; operator = Ast.Strict_not_equal } : level_item) ])) (relational)) in
let parsed = tried_1 in
let* tried_2 = (Parser_basics.refuse_operator ((parsed : _ Parser_basics.parsed).parser) ((Rlist.of_list [ "=="; "!=" ])) ("unsupported: loose equality, use `===` or `!==`")) in
tried_2;
Ok (parsed)
end

and relational (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let* tried_1 = (binary_level (parser) ((Rlist.of_list [ ({ punct = "<"; operator = Ast.Less } : level_item); ({ punct = "<="; operator = Ast.Less_or_equal } : level_item); ({ punct = ">"; operator = Ast.Greater } : level_item); ({ punct = ">="; operator = Ast.Greater_or_equal } : level_item) ])) (shift)) in
let parsed = tried_1 in
(if (Parser_basics.is_word ((parsed : _ Parser_basics.parsed).parser) ("in")) then (begin
Error ((Parser_basics.fault_here ((parsed : _ Parser_basics.parsed).parser) ("unsupported: `in`")))
end)
else ((if (Parser_basics.is_word ((parsed : _ Parser_basics.parsed).parser) ("instanceof")) then (begin
let site = (Parser_basics.current_position ((parsed : _ Parser_basics.parsed).parser)) in
let class_at = (Parser_basics.next_state ((parsed : _ Parser_basics.parsed).parser)) in
(match ((Parser_basics.current_token (class_at)) : Lexer.token).kind with
| Lexer.Name (name) when (Rlist.contains ~eq:Rstr.is_eq ((class_at : Parser_basics.state).class_names) (name)) -> (Ok ((let evaluated_1 = (Parser_basics.next_state (class_at)) in
let evaluated_2 = Ast.Instance_of ((parsed : _ Parser_basics.parsed).value, Ast.Name (name, Ast.Unresolved, (Parser_basics.current_position (class_at))), name, site) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed))))
| _ -> ((Class_desugaring.class_refused ((parsed : _ Parser_basics.parsed).parser) (Class_desugaring.Instanceof_other))))
end)
else (begin
Ok (parsed)
end))))
end

and shift (parser : Parser_basics.state) : Parser_basics.parsed_expression =
(binary_level (parser) ((Rlist.of_list [ ({ punct = "<<"; operator = Ast.Shift_left } : level_item); ({ punct = ">>"; operator = Ast.Shift_right } : level_item); ({ punct = ">>>"; operator = Ast.Shift_right_unsigned } : level_item) ])) (additive))

and additive (parser : Parser_basics.state) : Parser_basics.parsed_expression =
(binary_level (parser) ((Rlist.of_list [ ({ punct = "+"; operator = Ast.Add } : level_item); ({ punct = "-"; operator = Ast.Subtract } : level_item) ])) (multiplicative))

and multiplicative (parser : Parser_basics.state) : Parser_basics.parsed_expression =
(binary_level (parser) ((Rlist.of_list [ ({ punct = "*"; operator = Ast.Multiply } : level_item); ({ punct = "/"; operator = Ast.Divide } : level_item); ({ punct = "%"; operator = Ast.Remainder } : level_item) ])) (exponent))

and exponent (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let* tried_1 = (unary (parser)) in
let base = tried_1 in
(if (Parser_basics.is_punct ((base : _ Parser_basics.parsed).parser) ("**")) then (begin
let site = (Parser_basics.current_position ((base : _ Parser_basics.parsed).parser)) in
let raised = (Parser_basics.next_state ((base : _ Parser_basics.parsed).parser)) in
let* tried_2 = (exponent (raised)) in
let power = tried_2 in
let* tried_3 = (operand_spelled (({ at = parser; operand = (base : _ Parser_basics.parsed).value } : operand_spelled_argument))) in
tried_3;
let* tried_4 = (operand_spelled (({ at = raised; operand = (power : _ Parser_basics.parsed).value } : operand_spelled_argument))) in
tried_4;
Ok (({ parser = (power : _ Parser_basics.parsed).parser; value = Ast.Binary (Ast.Power, (base : _ Parser_basics.parsed).value, (power : _ Parser_basics.parsed).value, site) } : _ Parser_basics.parsed))
end)
else (begin
Ok (base)
end))
end

and unary (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let site = (Parser_basics.current_position (parser)) in
let* tried_1 = (match ((Parser_basics.current_token (parser)) : Lexer.token).kind with
| Lexer.Punct ("!") -> (Ok (Operator (Ast.Not)))
| Lexer.Punct ("-") -> (Ok (Operator (Ast.Negate)))
| Lexer.Punct ("+") -> (Ok (Operator (Ast.Plus)))
| Lexer.Name ("typeof") -> (Ok (Operator (Ast.Type_of)))
| Lexer.Punct ("++") -> (Ok (Prefixed (Ast.Increment)))
| Lexer.Punct ("--") -> (Ok (Prefixed (Ast.Decrement)))
| Lexer.Punct ("~") -> (Ok (Operator (Ast.Bit_not)))
| _ -> (Ok (No_operator))) in
let operator = tried_1 in
(match operator with
| Operator (unary_operator) -> (begin
let* tried_2 = (unary ((Parser_basics.next_state (parser)))) in
let parsed = tried_2 in
Ok (({ parser = (parsed : _ Parser_basics.parsed).parser; value = Ast.Unary (unary_operator, (parsed : _ Parser_basics.parsed).value, site) } : _ Parser_basics.parsed))
end)
| Prefixed (step) -> (begin
let* tried_3 = (unary ((Parser_basics.next_state (parser)))) in
let parsed = tried_3 in
let* tried_4 = (target_here ((parsed : _ Parser_basics.parsed).parser) (({ tree = (parsed : _ Parser_basics.parsed).value; at = site } : assigned))) in
let target = tried_4 in
Ok (({ parser = (parsed : _ Parser_basics.parsed).parser; value = Ast.Update (target, step, Ast.Prefix, site) } : _ Parser_basics.parsed))
end)
| No_operator -> ((postfix (parser))))
end

and postfix (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let site = (Parser_basics.current_position (parser)) in
let* tried_1 = (call_or_member (parser)) in
let parsed = tried_1 in
let current = (Parser_basics.current_token ((parsed : _ Parser_basics.parsed).parser)) in
let step = (if (Equality.break_is_eq ((current : Lexer.token).before) (Lexer.New_line)) then (begin
No_step
end)
else ((if (Equality.token_kind_is_eq ((current : Lexer.token).kind) (Lexer.Punct ("++"))) then (begin
Stepped (Ast.Increment)
end)
else ((if (Equality.token_kind_is_eq ((current : Lexer.token).kind) (Lexer.Punct ("--"))) then (begin
Stepped (Ast.Decrement)
end)
else (begin
No_step
end)))))) in
(match step with
| Stepped (direction) -> (begin
let* tried_2 = (target_here ((parsed : _ Parser_basics.parsed).parser) (({ tree = (parsed : _ Parser_basics.parsed).value; at = site } : assigned))) in
let target = tried_2 in
Ok ((let evaluated_1 = (Parser_basics.next_state ((parsed : _ Parser_basics.parsed).parser)) in
let evaluated_2 = Ast.Update (target, direction, Ast.Postfix, site) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed)))
end)
| No_step -> (Ok (parsed)))
end

(* port-suspect 4 long-function: 78 lines (Roc line 1640) *)
and call_or_member (parser : Parser_basics.state) : Parser_basics.parsed_expression =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 1640) *)
let exception Early_return of Parser_basics.parsed_expression in
try
begin
let first = (match (primary (parser)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let state = ref ((first : _ Parser_basics.parsed).parser) in
let built = ref ((first : _ Parser_basics.parsed).value) in
let optional = ref (false) in
let more = ref (true) in
while !more do
begin
let current = (Parser_basics.current_token (!state)) in
let site = (Parser_basics.position_of_token (current)) in
(match (current : Lexer.token).kind with
| Lexer.Punct (".") -> (begin
let name_found = (match (Parser_basics.name_after_dot ((Parser_basics.next_state (!state)))) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
built := (Class_desugaring.member_of (!state) (({ object_ = !built; key = (name_found : _ Parser_basics.parsed).value; at = site } : Class_desugaring.member_read)));
state := (name_found : _ Parser_basics.parsed).parser;
()
end)
| Lexer.Punct ("?.") -> (begin
let onward = (Parser_basics.next_state (!state)) in
optional := true;
(match ((Parser_basics.current_token (onward)) : Lexer.token).kind with
| Lexer.Name (text) -> (begin
built := Ast.Optional_member (!built, text, site);
state := (Parser_basics.next_state (onward));
()
end)
| Lexer.Punct ("[") -> (begin
let index_key = (match (expression ((Parser_basics.next_state (onward)))) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let closed = (match (Parser_basics.expect_punct ((index_key : _ Parser_basics.parsed).parser) ("]")) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
built := Ast.Optional_index (!built, (index_key : _ Parser_basics.parsed).value, site);
state := closed;
()
end)
| Lexer.Punct ("(") -> (begin
let call_arguments = (match (arguments (onward)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
built := Ast.Optional_call (!built, (call_arguments : _ Parser_basics.parsed).value, site);
state := (call_arguments : _ Parser_basics.parsed).parser;
()
end)
| other -> ((raise (Early_return (Error ((Parser_basics.fault_here (onward) (("expected a property's name, `[` or `(` after `?.`, found " ^ ((Parser_basics.token_text (other))))))))))))
end)
| Lexer.Punct ("[") -> (begin
let index_key = (match (expression ((Parser_basics.next_state (!state)))) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let onward = (match (Parser_basics.expect_punct ((index_key : _ Parser_basics.parsed).parser) ("]")) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
built := Ast.Index (!built, (index_key : _ Parser_basics.parsed).value, site);
state := onward;
()
end)
| Lexer.Punct ("(") -> (begin
let call_arguments = (match (arguments (!state)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
built := Ast.Call (!built, (call_arguments : _ Parser_basics.parsed).value, site);
state := (call_arguments : _ Parser_basics.parsed).parser;
()
end)
| Lexer.Template_whole (_) -> ((raise (Early_return (Error ((Parser_basics.fault_here (!state) ("unsupported: tagged templates")))))))
| Lexer.Template_head (_) -> ((raise (Early_return (Error ((Parser_basics.fault_here (!state) ("unsupported: tagged templates")))))))
| _ -> (begin
more := false;
()
end))
end
done;
let chained = (if !optional then (begin
Ast.Chain (!built)
end)
else (begin
!built
end)) in
Ok (({ parser = !state; value = chained } : _ Parser_basics.parsed))
end
with Early_return value -> value

and arguments (parser : Parser_basics.state) : (Ast.element Rlist.t Parser_basics.parsed, Lexer.fault) result =
(expression_list ((Parser_basics.next_state (parser))) (({ close = ")"; what = "an argument" } : closing)))

(* port-suspect 4 long-function: 41 lines (Roc line 1736) *)
and expression_list (parser : Parser_basics.state) (closing : closing) : (Ast.element Rlist.t Parser_basics.parsed, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 1736) *)
let exception Early_return of (Ast.element Rlist.t Parser_basics.parsed, Lexer.fault) result in
try
begin
let ({ close = close; what = what; _ } : closing) = closing in
let state = ref (parser) in
let items = ref (Rlist.empty) in
while (not ((Parser_basics.is_punct (!state) (close)))) do
begin
(if (Parser_basics.is_punct (!state) (",")) then (begin
raise (Early_return (Error ((Parser_basics.fault_here (!state) (("unsupported: holes in an array (`,,`), or a missing " ^ (what)))))))
end));
let spreads = (Parser_basics.is_punct (!state) ("...")) in
let start = (if spreads then (begin
(Parser_basics.next_state (!state))
end)
else (begin
!state
end)) in
let parsed_expression = (match (assignment (start)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let element = (if spreads then (begin
Ast.Spread ((parsed_expression : _ Parser_basics.parsed).value, (Parser_basics.current_position (!state)))
end)
else (begin
Ast.Single ((parsed_expression : _ Parser_basics.parsed).value)
end)) in
items := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1761) *)
(Rlist.append (!items) (element));
(if (Parser_basics.is_punct ((parsed_expression : _ Parser_basics.parsed).parser) (",")) then (begin
state := (Parser_basics.next_state ((parsed_expression : _ Parser_basics.parsed).parser));
()
end)
else ((if (Parser_basics.is_punct ((parsed_expression : _ Parser_basics.parsed).parser) (close)) then (begin
state := (parsed_expression : _ Parser_basics.parsed).parser;
()
end)
else (begin
raise (Early_return (Error ((Parser_basics.fault_here ((parsed_expression : _ Parser_basics.parsed).parser) (("expected `,` or `" ^ (close) ^ "`, found " ^ ((Parser_basics.token_text (((Parser_basics.current_token ((parsed_expression : _ Parser_basics.parsed).parser)) : Lexer.token).kind)))))))))
end))))
end
done;
Ok (({ parser = (Parser_basics.next_state (!state)); value = !items } : _ Parser_basics.parsed))
end
with Early_return value -> value

and expression (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let* tried_1 = (assignment (parser)) in
let parsed_expression = tried_1 in
(if (Parser_basics.is_punct ((parsed_expression : _ Parser_basics.parsed).parser) (",")) then (begin
Error ((Parser_basics.fault_here ((parsed_expression : _ Parser_basics.parsed).parser) ("unsupported: the comma operator")))
end)
else (begin
Ok (parsed_expression)
end))
end

(* port-suspect 4 long-function: 71 lines (Roc line 1779) *)
and primary (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let* tried_1 = (Parser_basics.refuse_unsupported_word (parser)) in
tried_1;
let current = (Parser_basics.current_token (parser)) in
let site = (Parser_basics.position_of_token (current)) in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1783) *)
let after = (Parser_basics.next_state (parser)) in
(match (current : Lexer.token).kind with
| Lexer.Name ("this") -> ((Class_desugaring.this_expression (parser)))
| Lexer.Name ("super") -> ((super_expression (parser)))
| Lexer.Number (number, spelling) -> (Ok (({ parser = after; value = Ast.Number (number, spelling) } : _ Parser_basics.parsed)))
| Lexer.Text (text) -> (Ok (({ parser = after; value = Ast.Text (text) } : _ Parser_basics.parsed)))
| Lexer.Template_whole (text) -> (Ok (({ parser = after; value = Ast.Template ((Rlist.of_list [ text ]), Rlist.empty, Rlist.empty) } : _ Parser_basics.parsed)))
| Lexer.Template_head (text) -> ((template_rest (after) (({ head = text; opens = (current : Lexer.token).opens } : template_rest_argument))))
| Lexer.Name ("true") -> (Ok (({ parser = after; value = Ast.Boolean (true) } : _ Parser_basics.parsed)))
| Lexer.Name ("false") -> (Ok (({ parser = after; value = Ast.Boolean (false) } : _ Parser_basics.parsed)))
| Lexer.Name ("null") -> (Ok (({ parser = after; value = Ast.Null } : _ Parser_basics.parsed)))
| Lexer.Name ("undefined") -> (Ok (({ parser = after; value = Ast.Undefined } : _ Parser_basics.parsed)))
| Lexer.Name ("new") -> (begin
(if (Parser_basics.is_punct (after) (".")) then (begin
Error ((Parser_basics.fault_here (after) ("unsupported: `new.target`")))
end)
else (begin
let* tried_2 = (new_callee (after)) in
let callee = tried_2 in
let* given = ((if (Parser_basics.is_punct ((callee : _ Parser_basics.parsed).parser) ("(")) then (begin
let* tried_3 = (arguments ((callee : _ Parser_basics.parsed).parser)) in
Ok (tried_3)
end)
else (begin
Ok (({ parser = (callee : _ Parser_basics.parsed).parser; value = Rlist.empty } : _ Parser_basics.parsed))
end))) in
(match (callee : _ Parser_basics.parsed).value with
| Ast.Name (name, _, _) when (Rlist.contains ~eq:Rstr.is_eq (((callee : _ Parser_basics.parsed).parser : Parser_basics.state).class_names) (name)) -> (begin
let called = Ast.Call ((callee : _ Parser_basics.parsed).value, (given : _ Parser_basics.parsed).value, site) in
Ok (({ parser = (given : _ Parser_basics.parsed).parser; value = called } : _ Parser_basics.parsed))
end)
| _ -> (begin
let made = Ast.New ((callee : _ Parser_basics.parsed).value, (given : _ Parser_basics.parsed).value, site) in
Ok (({ parser = (given : _ Parser_basics.parsed).parser; value = made } : _ Parser_basics.parsed))
end))
end))
end)
| Lexer.Name ("function") -> ((function_expression (after) (site)))
| Lexer.Name (text) -> (begin
(if (Parser_basics.is_reserved (text)) then (begin
Error ((Parser_basics.fault_here (parser) (("`" ^ (text) ^ "` can't start an expression"))))
end)
else (begin
Ok (({ parser = after; value = Ast.Name (text, Ast.Unresolved, site) } : _ Parser_basics.parsed))
end))
end)
| Lexer.Punct ("(") -> (begin
let* tried_4 = (expression (after)) in
let parsed_expression = tried_4 in
let* tried_5 = (Parser_basics.expect_punct ((parsed_expression : _ Parser_basics.parsed).parser) (")")) in
let onward = tried_5 in
Ok (({ parser = onward; value = (parsed_expression : _ Parser_basics.parsed).value } : _ Parser_basics.parsed))
end)
| Lexer.Punct ("[") -> (begin
let* tried_6 = (expression_list (after) (({ close = "]"; what = "item" } : closing))) in
let items = tried_6 in
Ok (({ parser = (items : _ Parser_basics.parsed).parser; value = Ast.Array_lit ((items : _ Parser_basics.parsed).value, site) } : _ Parser_basics.parsed))
end)
| Lexer.Punct ("{") -> ((object_rest (after)))
| Lexer.Punct ("/") -> (Error ((Parser_basics.fault_here (parser) ("unsupported: regular expressions"))))
| Lexer.Punct ("#") -> ((Parser_basics.refusal_here (parser) (Parser_basics.Private_names)))
| Lexer.Punct ("@") -> (Error ((Parser_basics.fault_here (parser) ("unsupported: decorators"))))
| other -> (Error ((Parser_basics.fault_here (parser) (("expected an expression, found " ^ ((Parser_basics.token_text (other)))))))))
end

and function_expression (
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1075) *)
after : Parser_basics.state) (site : Lexer.source_position) : Parser_basics.parsed_expression =
begin
let* tried_1 = (function_rest (after) (site) (Expressed)) in
let definition = tried_1 in
let name = ((definition : _ Parser_basics.parsed).value : Ast.function_definition).function_name in
(if (Rstr.is_eq (name) ("")) then (begin
Ok (({ parser = (definition : _ Parser_basics.parsed).parser; value = Ast.Function ((definition : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end)
else (let statements = (let evaluated_1 = Ast.Declare (Ast.Self_name, (Rlist.of_list [ (let evaluated_1 = Ast.Leaf (Ast.To_name (name, Ast.Unresolved, site)) in
let evaluated_2 = Ast.Initialized (Ast.Function ((definition : _ Parser_basics.parsed).value)) in
({ declarator_pattern = evaluated_1; declarator_init = evaluated_2; declarator_position = site } : Ast.declarator)) ])) in
let evaluated_2 = Ast.Return (Ast.Name (name, Ast.Unresolved, site)) in
(Rlist.of_list [ evaluated_1; evaluated_2 ])) in
let wrapper = ({ function_name = ""; function_parameters = Rlist.empty; function_binding = Ast.Plain; function_names = (Rlist.of_list [ name ]); function_statements = statements; function_capture = Ast.Captures; function_form = Ast.Ordinary; function_position = site } : Ast.function_definition) in
Ok ((let evaluated_1 = ({ ((definition : _ Parser_basics.parsed).parser) with functions = (U64.plus (((definition : _ Parser_basics.parsed).parser : Parser_basics.state).functions) (1)) } : Parser_basics.state) in
let evaluated_2 = Ast.Call (Ast.Function (wrapper), Rlist.empty, site) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed)))))
end

and function_rest (parser : Parser_basics.state) (site : Lexer.source_position) (naming : naming) : parsed_function =
begin
(if (Parser_basics.is_punct (parser) ("*")) then (begin
(Parser_basics.refusal_here (parser) (Parser_basics.Generators))
end)
else (let* tried_2 = (match ((Parser_basics.current_token (parser)) : Lexer.token).kind with
| Lexer.Name (_) -> (begin
let* tried_1 = (Parser_basics.name_here (parser) ("a function's name")) in
let name_found = tried_1 in
Ok (name_found)
end)
| _ -> ((match naming with
| Declared -> (Error ((Parser_basics.fault_here (parser) ("a function declaration without a name"))))
| Expressed -> (Ok (({ parser = parser; value = "" } : _ Parser_basics.parsed)))))) in
let function_name = tried_2 in
let* tried_3 = (parameter_list (({ ((function_name : _ Parser_basics.parsed).parser) with receiver = Parser_basics.No_receiver } : Parser_basics.state))) in
let parameters = tried_3 in
let* tried_4 = (function_body ((parameters : _ Parser_basics.parsed).parser) (({ name = (function_name : _ Parser_basics.parsed).value; parameters = (parameters : _ Parser_basics.parsed).value; at = site; before = ((function_name : _ Parser_basics.parsed).parser : Parser_basics.state).functions } : signature))) in
let made = tried_4 in
Ok (({ (made) with parser = ({ ((made : _ Parser_basics.parsed).parser) with receiver = (parser : Parser_basics.state).receiver } : Parser_basics.state) } : _ Parser_basics.parsed))))
end

and new_callee (parser : Parser_basics.state) : Parser_basics.parsed_expression =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 1854) *)
let exception Early_return of Parser_basics.parsed_expression in
try
begin
let first = (match (primary (parser)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let state = ref ((first : _ Parser_basics.parsed).parser) in
let built = ref ((first : _ Parser_basics.parsed).value) in
let more = ref (true) in
while !more do
begin
let current = (Parser_basics.current_token (!state)) in
let site = (Parser_basics.position_of_token (current)) in
(match (current : Lexer.token).kind with
| Lexer.Punct (".") -> (begin
let name_found = (match (Parser_basics.name_after_dot ((Parser_basics.next_state (!state)))) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
built := Ast.Member (!built, (name_found : _ Parser_basics.parsed).value, site);
state := (name_found : _ Parser_basics.parsed).parser;
()
end)
| Lexer.Punct ("[") -> (begin
let index_key = (match (expression ((Parser_basics.next_state (!state)))) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let onward = (match (Parser_basics.expect_punct ((index_key : _ Parser_basics.parsed).parser) ("]")) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
built := Ast.Index (!built, (index_key : _ Parser_basics.parsed).value, site);
state := onward;
()
end)
| _ -> (begin
more := false;
()
end))
end
done;
Ok (({ parser = !state; value = !built } : _ Parser_basics.parsed))
end
with Early_return value -> value

and object_rest (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let state = (parser) in
let parts = (Rlist.empty) in
let rec loop_1 state parts =
(if (not ((Parser_basics.is_punct (state) ("}")))) then (begin
let* parsed = ((if (Parser_basics.is_punct (state) ("...")) then (begin
let* tried_1 = (assignment ((Parser_basics.next_state (state)))) in
let spread = tried_1 in
Ok (({ parser = (spread : _ Parser_basics.parsed).parser; value = Ast.Object_spread ((spread : _ Parser_basics.parsed).value, (Parser_basics.current_position (state))) } : _ Parser_basics.parsed))
end)
else (begin
let* tried_2 = (property (state)) in
let field = tried_2 in
Ok (({ parser = (field : _ Parser_basics.parsed).parser; value = Ast.Field ((field : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end))) in
let parts = (Rlist.append (parts) ((parsed : _ Parser_basics.parsed).value)) in
let* tried_3 = (Parser_basics.after_part ((parsed : _ Parser_basics.parsed).parser) ("}") ("an object")) in
let state = tried_3 in
(loop_1 (state) (parts))
end)
else (Ok ((let evaluated_1 = (Parser_basics.next_state (state)) in
let evaluated_2 = Ast.Object_lit (parts) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed)))))
in
loop_1 state parts
end

(* port-suspect 4 long-function: 81 lines (Roc line 1936) *)
and property (parser : Parser_basics.state) : (Ast.property Parser_basics.parsed, Lexer.fault) result =
begin
let current = (Parser_basics.current_token (parser)) in
let site = (Parser_basics.position_of_token (current)) in
let* tried_1 = (match (current : Lexer.token).kind with
| Lexer.Name (text) -> (begin
let next = ((Parser_basics.next_token (parser)) : Lexer.token).kind in
(if (((((Rstr.is_eq (text) ("get"))) || ((((Rstr.is_eq (text) ("set"))) || ((Rstr.is_eq (text) ("async"))))))) && (((not (Equality.token_kind_is_eq (next) (Lexer.Punct (":")))) && (((not (Equality.token_kind_is_eq (next) (Lexer.Punct ("(")))) && (((not (Equality.token_kind_is_eq (next) (Lexer.Punct (",")))) && (not (Equality.token_kind_is_eq (next) (Lexer.Punct ("}"))))))))))) then (begin
(Parser_basics.refusal_here (parser) (Parser_basics.Accessors))
end)
else (begin
Ok (text)
end))
end)
| Lexer.Text (text) -> (Ok (text))
| Lexer.Number (number, _) -> (Ok ((Number_text.text_for (number))))
| Lexer.Punct ("[") -> ((Parser_basics.refusal_here (parser) (Parser_basics.Computed_names)))
| Lexer.Punct ("*") -> ((Parser_basics.refusal_here (parser) (Parser_basics.Generators)))
| other -> (Error ((Parser_basics.fault_here (parser) (("expected a property's name, found " ^ ((Parser_basics.token_text (other))))))))) in
let key = tried_1 in
(if (((Rstr.is_eq (key) ("__proto__"))) && ((let evaluated_1 = ((Parser_basics.next_token (parser)) : Lexer.token).kind in
let evaluated_2 = Lexer.Punct (":") in
(Equality.token_kind_is_eq (evaluated_1) (evaluated_2))))) then (begin
Error ((Parser_basics.fault_here (parser) ((Rstr.concat ("unsupported: `__proto__:` in an object literal,") (" which sets the object's prototype")))))
end)
else (let receiver = (parser : Parser_basics.state).receiver in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1973) *)
let after = (Parser_basics.next_state (parser)) in
(if (Parser_basics.is_punct (after) (":")) then (begin
let* tried_2 = (assignment ((Parser_basics.next_state (after)))) in
let parsed_value = tried_2 in
Ok (({ parser = (parsed_value : _ Parser_basics.parsed).parser; value = ({ property_key = key; property_value = (Scope_layout.with_name_given ((parsed_value : _ Parser_basics.parsed).value) (key)) } : Ast.property) } : _ Parser_basics.parsed))
end)
else ((if (Parser_basics.is_punct (after) ("(")) then (begin
let* tried_3 = (parameter_list (({ (after) with receiver = Parser_basics.No_receiver } : Parser_basics.state))) in
let parameters = tried_3 in
let* tried_4 = (function_body ((parameters : _ Parser_basics.parsed).parser) (({ name = key; parameters = (parameters : _ Parser_basics.parsed).value; at = site; before = (after : Parser_basics.state).functions } : signature))) in
let definition = tried_4 in
Ok (({ parser = ({ ((definition : _ Parser_basics.parsed).parser) with receiver = receiver } : Parser_basics.state); value = ({ property_key = key; property_value = Ast.Function ((definition : _ Parser_basics.parsed).value) } : Ast.property) } : _ Parser_basics.parsed))
end)
else (begin
(match (current : Lexer.token).kind with
| Lexer.Name (text) -> (begin
(if (Parser_basics.is_reserved (text)) then (begin
Error ((Parser_basics.fault_here (parser) (("`" ^ (text) ^ "` is a reserved word, not a name"))))
end)
else (begin
Ok (({ parser = after; value = ({ property_key = text; property_value = Ast.Name (text, Ast.Unresolved, site) } : Ast.property) } : _ Parser_basics.parsed))
end))
end)
| _ -> ((Parser_basics.refusal_here (after) (Parser_basics.Colon_expected))))
end))))))
end

and super_expression (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 952) *)
let after = (Parser_basics.next_state (parser)) in
(match (parser : Parser_basics.state).receiver with
| Parser_basics.Constructing (code) -> ((match (code : Parser_basics.class_code).parent with
| Parser_basics.Extends (parent) -> (begin
(if (Parser_basics.is_punct (after) (".")) then (begin
(Class_desugaring.class_refused (parser) (Class_desugaring.Super_method_in_constructor))
end)
else ((if (not ((Parser_basics.is_punct (after) ("(")))) then (begin
(Class_desugaring.class_refused (parser) (Class_desugaring.Super_unexpected))
end)
else ((if (U64.is_gt ((code : Parser_basics.class_code).super_calls) (0)) then (begin
(Class_desugaring.class_refused (parser) (Class_desugaring.Super_twice))
end)
else ((if (U64.is_gt ((code : Parser_basics.class_code).this_uses) (0)) then (begin
(Class_desugaring.class_refused (parser) (Class_desugaring.This_before_super))
end)
else (begin
(super_call (parser) (parent))
end))))))))
end)
| Parser_basics.Base -> ((Class_desugaring.class_refused (parser) (Class_desugaring.Super_unexpected)))))
| Parser_basics.In_method (code) -> ((match (code : Parser_basics.class_code).parent with
| Parser_basics.Extends (parent) -> (begin
(if (Parser_basics.is_punct (after) (".")) then (begin
(Class_desugaring.super_method (parser) (({ code = code; parent = parent } : Class_desugaring.super_method)))
end)
else (begin
(Class_desugaring.class_refused (parser) (Class_desugaring.Super_unexpected))
end))
end)
| Parser_basics.Base -> ((Class_desugaring.class_refused (parser) (Class_desugaring.Super_unexpected)))))
| Parser_basics.In_static -> ((Class_desugaring.class_refused (parser) (Class_desugaring.Super_in_static)))
| Parser_basics.No_receiver -> ((Class_desugaring.class_refused (parser) (Class_desugaring.Super_unexpected))))
end

and super_call (parser : Parser_basics.state) (parent : Parser_basics.parsed_class) : Parser_basics.parsed_expression =
begin
let site = (Parser_basics.current_position (parser)) in
let* tried_1 = (arguments ((Parser_basics.next_state (parser)))) in
let given = tried_1 in
let made = (match ((given : _ Parser_basics.parsed).parser : Parser_basics.state).receiver with
| Parser_basics.Constructing (now) -> (now)
| _ -> ((Crash.crash "Parser.super_call: the arguments are parsed in the constructor"))) in
(if (U64.is_gt ((made : Parser_basics.class_code).this_uses) (0)) then (begin
(Class_desugaring.class_refused (parser) (Class_desugaring.This_before_super))
end)
else (begin
let called = ({ (made) with super_calls = (U64.plus ((made : Parser_basics.class_code).super_calls) (1)) } : Parser_basics.class_code) in
let this = Ast.Name ("this", Ast.Unresolved, site) in
Ok ((let evaluated_1 = ({ ((given : _ Parser_basics.parsed).parser) with receiver = Parser_basics.Constructing (called) } : Parser_basics.state) in
let evaluated_2 = (let evaluated_1 = Ast.Name (("#construct " ^ ((parent : Parser_basics.parsed_class).name)), Ast.Unresolved, site) in
let evaluated_2 = (Rlist.concat ((Rlist.of_list [ Ast.Single (this) ])) ((given : _ Parser_basics.parsed).value)) in
Ast.Call (evaluated_1, evaluated_2, site)) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed)))
end))
end

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; suggested: template_rest parser ~head ~opens (Roc line 1884) *)
and template_rest (parser : Parser_basics.state) (({ head = head; opens = opens; _ } : template_rest_argument) : template_rest_argument) : Parser_basics.parsed_expression =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 1884) *)
let exception Early_return of Parser_basics.parsed_expression in
try
begin
let state = ref (parser) in
let texts = ref ((Rlist.of_list [ head ])) in
let parts = ref (Rlist.empty) in
let places = ref ((Rlist.of_list [ opens ])) in
let open_ = ref (true) in
while !open_ do
begin
let parsed_expression = (match (expression (!state)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
parts := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1892) *)
(Rlist.append (!parts) ((parsed_expression : _ Parser_basics.parsed).value));
let closing = (Parser_basics.current_token ((parsed_expression : _ Parser_basics.parsed).parser)) in
(match (closing : Lexer.token).kind with
| Lexer.Template_middle (text) -> (begin
texts := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1896) *)
(Rlist.append (!texts) (text));
places := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1897) *)
(Rlist.append (!places) ((closing : Lexer.token).opens));
state := (Parser_basics.next_state ((parsed_expression : _ Parser_basics.parsed).parser));
()
end)
| Lexer.Template_tail (text) -> (begin
texts := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1901) *)
(Rlist.append (!texts) (text));
state := (Parser_basics.next_state ((parsed_expression : _ Parser_basics.parsed).parser));
open_ := false;
()
end)
| other -> ((raise (Early_return (Error ((Parser_basics.fault_here ((parsed_expression : _ Parser_basics.parsed).parser) (("expected `}` to close a template's `${`, found " ^ ((Parser_basics.token_text (other))))))))))))
end
done;
Ok (({ parser = !state; value = Ast.Template (!texts, !parts, !places) } : _ Parser_basics.parsed))
end
with Early_return value -> value

and pattern (parser : Parser_basics.state) (mode : pattern_mode) : (Ast.pattern Parser_basics.parsed, Lexer.fault) result =
(if (Parser_basics.is_punct (parser) ("[")) then (begin
(array_pattern ((Parser_basics.next_state (parser))) (mode))
end)
else ((if (Parser_basics.is_punct (parser) ("{")) then (begin
(object_pattern ((Parser_basics.next_state (parser))) (mode))
end)
else (begin
let site = (Parser_basics.current_position (parser)) in
(match mode with
| Declaring -> (begin
let* tried_1 = (Parser_basics.name_here (parser) ("a name to declare")) in
let name_found = tried_1 in
Ok (({ parser = (name_found : _ Parser_basics.parsed).parser; value = Ast.Leaf (Ast.To_name ((name_found : _ Parser_basics.parsed).value, Ast.Unresolved, site)) } : _ Parser_basics.parsed))
end)
| Assigning -> (begin
let* tried_2 = (call_or_member (parser)) in
let parsed = tried_2 in
let* tried_3 = (target_here ((parsed : _ Parser_basics.parsed).parser) (({ tree = (parsed : _ Parser_basics.parsed).value; at = site } : assigned))) in
let target = tried_3 in
Ok (({ parser = (parsed : _ Parser_basics.parsed).parser; value = Ast.Leaf (target) } : _ Parser_basics.parsed))
end))
end))))

and array_pattern (parser : Parser_basics.state) (mode : pattern_mode) : (Ast.pattern Parser_basics.parsed, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 690) *)
let exception Early_return of (Ast.pattern Parser_basics.parsed, Lexer.fault) result in
try
begin
let state = ref (parser) in
let items = ref (Rlist.empty) in
let rest = ref (Ast.No_rest) in
while (not ((Parser_basics.is_punct (!state) ("]")))) do
begin
(if (Parser_basics.is_punct (!state) (",")) then (begin
items := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 696) *)
(Rlist.append (!items) (Ast.Hole));
state := (Parser_basics.next_state (!state));
()
end)
else ((if (Parser_basics.is_punct (!state) ("...")) then (begin
let parsed = (match (pattern ((Parser_basics.next_state (!state))) (mode)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
(if (not ((Parser_basics.is_punct ((parsed : _ Parser_basics.parsed).parser) ("]")))) then (begin
raise (Early_return (Error ((Parser_basics.fault_here ((parsed : _ Parser_basics.parsed).parser) ("SyntaxError: Rest element must be last element")))))
end));
rest := Ast.Rest_of ((parsed : _ Parser_basics.parsed).value);
state := (parsed : _ Parser_basics.parsed).parser;
()
end)
else (begin
let parsed = (match (pattern (!state) (mode)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let defaulted = (match (default_after ((parsed : _ Parser_basics.parsed).parser) ((parsed : _ Parser_basics.parsed).value)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
items := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 713) *)
(Rlist.append (!items) (Ast.Item ((parsed : _ Parser_basics.parsed).value, (defaulted : _ Parser_basics.parsed).value)));
state := (match (Parser_basics.after_part ((defaulted : _ Parser_basics.parsed).parser) ("]") ("an array pattern")) with Ok value -> value | Error error -> raise (Early_return (Error error)));
()
end))))
end
done;
Ok ((let evaluated_1 = (Parser_basics.next_state (!state)) in
let evaluated_2 = Ast.Array_pattern (!items, !rest) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed)))
end
with Early_return value -> value

(* port-suspect 4 long-function: 67 lines (Roc line 726) *)
and object_pattern (parser : Parser_basics.state) (mode : pattern_mode) : (Ast.pattern Parser_basics.parsed, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 726) *)
let exception Early_return of (Ast.pattern Parser_basics.parsed, Lexer.fault) result in
try
begin
let state = ref (parser) in
let properties = ref (Rlist.empty) in
let rest = ref (Ast.No_rest) in
while (not ((Parser_basics.is_punct (!state) ("}")))) do
begin
(if (Parser_basics.is_punct (!state) ("...")) then (begin
let parsed = (match (pattern ((Parser_basics.next_state (!state))) (mode)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
(if (not ((Scope_layout.is_leaf ((parsed : _ Parser_basics.parsed).value)))) then (begin
raise (Early_return (Error ((Parser_basics.fault_here ((Parser_basics.next_state (!state))) ("SyntaxError: `...` must be followed by an assignable reference in assignment contexts")))))
end));
(if (not ((Parser_basics.is_punct ((parsed : _ Parser_basics.parsed).parser) ("}")))) then (begin
raise (Early_return (Error ((Parser_basics.fault_here ((parsed : _ Parser_basics.parsed).parser) ("SyntaxError: Rest element must be last element")))))
end));
rest := Ast.Rest_of ((parsed : _ Parser_basics.parsed).value);
state := (parsed : _ Parser_basics.parsed).parser;
()
end)
else (begin
let current = (Parser_basics.current_token (!state)) in
let site = (Parser_basics.position_of_token (current)) in
let key = (match (match (current : Lexer.token).kind with
| Lexer.Name (text) -> (Ok (text))
| Lexer.Text (text) -> (Ok (text))
| Lexer.Number (number, _) -> (Ok ((Number_text.text_for (number))))
| Lexer.Punct ("[") -> ((Parser_basics.refusal_here (!state) (Parser_basics.Computed_names)))
| other -> (Error ((Parser_basics.fault_here (!state) (("expected a property's name, found " ^ ((Parser_basics.token_text (other))))))))) with Ok value -> value | Error error -> raise (Early_return (Error error))) in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 766) *)
let after = (Parser_basics.next_state (!state)) in
let bound = (if (Parser_basics.is_punct (after) (":")) then (begin
(match (pattern ((Parser_basics.next_state (after))) (mode)) with Ok value -> value | Error error -> raise (Early_return (Error error)))
end)
else (begin
(match (current : Lexer.token).kind with
| Lexer.Name (text) when (Rlist.contains ~eq:Rstr.is_eq ((parser : Parser_basics.state).class_names) (text)) -> (begin
let redeclared = (Parser_basics.class_redeclared (text)) in
raise (Early_return (Error ((Parser_basics.fault_here (!state) (redeclared)))))
end)
| Lexer.Name (text) when (not ((Parser_basics.is_reserved (text)))) -> (({ parser = after; value = Ast.Leaf (Ast.To_name (text, Ast.Unresolved, site)) } : _ Parser_basics.parsed))
| _ -> ((raise (Early_return ((Parser_basics.refusal_here (after) (Parser_basics.Colon_expected)))))))
end)) in
let defaulted = (match (default_after ((bound : _ Parser_basics.parsed).parser) ((bound : _ Parser_basics.parsed).value)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
properties := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 783) *)
(Rlist.append (!properties) (({ property_pattern_key = key; property_pattern_pattern = (bound : _ Parser_basics.parsed).value; property_pattern_default = (defaulted : _ Parser_basics.parsed).value } : Ast.property_pattern)));
state := (match (Parser_basics.after_part ((defaulted : _ Parser_basics.parsed).parser) ("}") ("an object pattern")) with Ok value -> value | Error error -> raise (Early_return (Error error)));
()
end))
end
done;
Ok ((let evaluated_1 = (Parser_basics.next_state (!state)) in
let evaluated_2 = Ast.Object_pattern (!properties, !rest) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed)))
end
with Early_return value -> value

and declaration (parser : Parser_basics.state) (binding : Ast.binding) : (Ast.statement Parser_basics.parsed, Lexer.fault) result =
begin
let* tried_1 = (declarators ((Parser_basics.next_state (parser))) (binding)) in
let parsed = tried_1 in
let* tried_2 = (Parser_basics.end_of_statement ((parsed : _ Parser_basics.parsed).parser)) in
let onward = tried_2 in
Ok (({ parser = onward; value = Ast.Declare (binding, (parsed : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end

and declarators (parser : Parser_basics.state) (binding : Ast.binding) : (Ast.declarator Rlist.t Parser_basics.parsed, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 609) *)
let exception Early_return of (Ast.declarator Rlist.t Parser_basics.parsed, Lexer.fault) result in
try
begin
let state = ref (parser) in
let out = ref (Rlist.empty) in
let more = ref (true) in
while !more do
begin
let site = (Parser_basics.current_position (!state)) in
let bound = (match (pattern (!state) (Declaring)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
(if (Parser_basics.is_punct ((bound : _ Parser_basics.parsed).parser) ("=")) then (begin
let parsed_expression = (match (assignment ((Parser_basics.next_state ((bound : _ Parser_basics.parsed).parser)))) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 618) *)
(Rlist.append (!out) (({ declarator_pattern = (bound : _ Parser_basics.parsed).value; declarator_init = Ast.Initialized ((Scope_layout.named_for ((parsed_expression : _ Parser_basics.parsed).value) ((bound : _ Parser_basics.parsed).value))); declarator_position = site } : Ast.declarator)));
state := (parsed_expression : _ Parser_basics.parsed).parser;
()
end)
else ((if (not ((Scope_layout.is_leaf ((bound : _ Parser_basics.parsed).value)))) then (begin
raise (Early_return (Error ((Parser_basics.fault_here ((bound : _ Parser_basics.parsed).parser) ("SyntaxError: Missing initializer in destructuring declaration")))))
end)
else ((if (Ast.binding_is_eq (binding) (Ast.Const)) then (begin
raise (Early_return (Error ((Parser_basics.fault_here ((bound : _ Parser_basics.parsed).parser) ("a `const` without a value")))))
end)
else (begin
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 634) *)
(Rlist.append (!out) (({ declarator_pattern = (bound : _ Parser_basics.parsed).value; declarator_init = Ast.Uninitialized; declarator_position = site } : Ast.declarator)));
state := (bound : _ Parser_basics.parsed).parser;
()
end))))));
(if (Parser_basics.is_punct (!state) (",")) then (begin
state := (Parser_basics.next_state (!state));
()
end)
else (begin
more := false;
()
end))
end
done;
Ok (({ parser = !state; value = !out } : _ Parser_basics.parsed))
end
with Early_return value -> value

and if_statement (parser : Parser_basics.state) : (Ast.statement Parser_basics.parsed, Lexer.fault) result =
begin
let* tried_1 = (Parser_basics.expect_punct ((Parser_basics.next_state (parser))) ("(")) in
let onward = tried_1 in
let* tried_2 = (expression (onward)) in
let test = tried_2 in
let* tried_3 = (Parser_basics.expect_punct ((test : _ Parser_basics.parsed).parser) (")")) in
let closed = tried_3 in
let* tried_4 = (body_statement (closed)) in
let yes = tried_4 in
(if (Parser_basics.is_word ((yes : _ Parser_basics.parsed).parser) ("else")) then (begin
let* tried_5 = (body_statement ((Parser_basics.next_state ((yes : _ Parser_basics.parsed).parser)))) in
let no = tried_5 in
Ok (({ parser = (no : _ Parser_basics.parsed).parser; value = Ast.If ((test : _ Parser_basics.parsed).value, (yes : _ Parser_basics.parsed).value, (no : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end)
else (begin
Ok (({ parser = (yes : _ Parser_basics.parsed).parser; value = Ast.If ((test : _ Parser_basics.parsed).value, (yes : _ Parser_basics.parsed).value, Ast.Empty) } : _ Parser_basics.parsed))
end))
end

and labelled_statement (parser : Parser_basics.state) (name : Rstr.t) : (Ast.statement Parser_basics.parsed, Lexer.fault) result =
begin
(if (((Rlist.contains ~eq:Parser_basics.enclosure_is_eq ((parser : Parser_basics.state).enclosing) (Parser_basics.Loop_label (name)))) || ((Rlist.contains ~eq:Parser_basics.enclosure_is_eq ((parser : Parser_basics.state).enclosing) (Parser_basics.Block_label (name))))) then (begin
Error ((Parser_basics.fault_here (parser) (("SyntaxError: Label '" ^ (name) ^ "' has already been declared"))))
end)
else (let after_colon = (Parser_basics.next_state ((Parser_basics.next_state (parser)))) in
let enclosure = (if (Parser_basics.is_loop_start (after_colon)) then (begin
Parser_basics.Loop_label (name)
end)
else (begin
Parser_basics.Block_label (name)
end)) in
let number = (Rlist.len ((Parser_basics.label_names ((parser : Parser_basics.state).enclosing)))) in
let* tried_1 = (body_statement ((Parser_basics.state_inside (after_colon) (enclosure)))) in
let body = tried_1 in
let labelled = (match (body : _ Parser_basics.parsed).value with
| Ast.While (loop) -> (Ast.While (({ (loop) with while_labels = (Rlist.append ((loop : Ast.while_loop).while_labels) (number)) } : Ast.while_loop)))
| Ast.For (loop) -> (Ast.For (({ (loop) with for_labels = (Rlist.append ((loop : Ast.for_loop).for_labels) (number)) } : Ast.for_loop)))
| Ast.For_of (loop) -> (Ast.For_of (({ (loop) with for_of_labels = (Rlist.append ((loop : Ast.for_of_loop).for_of_labels) (number)) } : Ast.for_of_loop)))
| other -> (Ast.Labelled (number, other))) in
Ok (({ parser = (Parser_basics.state_outside ((body : _ Parser_basics.parsed).parser) (parser)); value = labelled } : _ Parser_basics.parsed))))
end

(* port-suspect 4 long-function: 69 lines (Roc line 231) *)
and loop_statement (parser : Parser_basics.state) : (Ast.statement Parser_basics.parsed, Lexer.fault) result =
begin

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 232) *)
let before = (parser : Parser_basics.state).functions in
let* tried_1 = (Parser_basics.expect_punct ((Parser_basics.next_state (parser))) ("(")) in
let onward = tried_1 in
let binding_word = (if (Parser_basics.is_word (onward) ("let")) then (begin
Bound (Ast.Let)
end)
else ((if (Parser_basics.is_word (onward) ("const")) then (begin
Bound (Ast.Const)
end)
else (begin
Unbound
end)))) in
let past_binding = (Parser_basics.after_binding ((Parser_basics.next_state (onward)))) in
(match binding_word with
| Bound (binding) when (Parser_basics.is_word (past_binding) ("of")) -> (begin
(iteration_rest ((Parser_basics.next_state (onward))) (binding))
end)
| Bound (_) when (Parser_basics.is_word (past_binding) ("in")) -> (begin
Error ((Parser_basics.fault_here (onward) ("unsupported: `for ... in` (use `for ... of` over Object.keys)")))
end)
| _ -> (begin
let* tried_4 = (match binding_word with
| Bound (binding) -> (begin
let* tried_2 = (declarators ((Parser_basics.next_state (onward))) (binding)) in
let parsed = tried_2 in
Ok (({ parser = (parsed : _ Parser_basics.parsed).parser; value = Ast.Declare (binding, (parsed : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end)
| Unbound -> ((if (Parser_basics.is_punct (onward) (";")) then (begin
Ok (({ parser = onward; value = Ast.Empty } : _ Parser_basics.parsed))
end)
else (begin
let* tried_3 = (expression (onward)) in
let parsed_expression = tried_3 in
Ok (({ parser = (parsed_expression : _ Parser_basics.parsed).parser; value = Ast.Expression ((parsed_expression : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end)))) in
let init = tried_4 in
let* tried_5 = (Parser_basics.expect_punct ((init : _ Parser_basics.parsed).parser) (";")) in
let past_init = tried_5 in
let* test = ((if (Parser_basics.is_punct (past_init) (";")) then (begin
Ok (({ parser = past_init; value = Ast.Always } : _ Parser_basics.parsed))
end)
else (begin
let* tried_6 = (expression (past_init)) in
let parsed_expression = tried_6 in
Ok (({ parser = (parsed_expression : _ Parser_basics.parsed).parser; value = Ast.Tested ((parsed_expression : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end))) in
let* tried_7 = (Parser_basics.expect_punct ((test : _ Parser_basics.parsed).parser) (";")) in
let past_test = tried_7 in
let* update = ((if (Parser_basics.is_punct (past_test) (")")) then (begin
Ok (({ parser = past_test; value = Ast.No_update } : _ Parser_basics.parsed))
end)
else (begin
let* tried_8 = (expression (past_test)) in
let parsed_expression = tried_8 in
Ok (({ parser = (parsed_expression : _ Parser_basics.parsed).parser; value = Ast.Updated ((parsed_expression : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end))) in
let* tried_9 = (Parser_basics.expect_punct ((update : _ Parser_basics.parsed).parser) (")")) in
let closed = tried_9 in
let* tried_10 = (body_statement ((Parser_basics.state_inside (closed) (Parser_basics.Looping)))) in
let looped = tried_10 in
let body = ({ (looped) with parser = (Parser_basics.state_outside ((looped : _ Parser_basics.parsed).parser) (closed)) } : _ Parser_basics.parsed) in
let* tried_11 = (Scope_layout.scope_names (Rlist.empty) ((Rlist.of_list [ (init : _ Parser_basics.parsed).value ]))) in
let loop = (let evaluated_2 = tried_11 in
let evaluated_7 = (Parser_basics.capture_since ((body : _ Parser_basics.parsed).parser) (before)) in
({ for_labels = Rlist.empty; for_names = evaluated_2; for_init = (init : _ Parser_basics.parsed).value; for_test = (test : _ Parser_basics.parsed).value; for_update = (update : _ Parser_basics.parsed).value; for_body = (body : _ Parser_basics.parsed).value; for_capture = evaluated_7 } : Ast.for_loop)) in
Ok (({ parser = (body : _ Parser_basics.parsed).parser; value = Ast.For (loop) } : _ Parser_basics.parsed))
end))
end

and iteration_rest (parser : Parser_basics.state) (binding : Ast.binding) : (Ast.statement Parser_basics.parsed, Lexer.fault) result =
begin
let site = (Parser_basics.current_position (parser)) in
let* tried_1 = (pattern (parser) (Declaring)) in
let bound = tried_1 in
let names = (Ast.pattern_names ((bound : _ Parser_basics.parsed).value)) in
(match (Scope_layout.repeated_name (names)) with
| Ok (name) -> (Error ((Scope_layout.redeclaration (site) (name))))
| Error (Scope_layout.None_repeated) -> (();
let* tried_2 = (assignment ((Parser_basics.next_state ((bound : _ Parser_basics.parsed).parser)))) in
let parsed_expression = tried_2 in
let* tried_3 = (Parser_basics.expect_punct ((parsed_expression : _ Parser_basics.parsed).parser) (")")) in
let onward = tried_3 in

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 318) *)
let before = (onward : Parser_basics.state).functions in
let* tried_4 = (body_statement ((Parser_basics.state_inside (onward) (Parser_basics.Looping)))) in
let looped = tried_4 in
let body = ({ (looped) with parser = (Parser_basics.state_outside ((looped : _ Parser_basics.parsed).parser) (onward)) } : _ Parser_basics.parsed) in
let loop = ({ for_of_labels = Rlist.empty; for_of_binding = binding; for_of_pattern = (bound : _ Parser_basics.parsed).value; for_of_names = names; for_of_iterable = (parsed_expression : _ Parser_basics.parsed).value; for_of_body = (body : _ Parser_basics.parsed).value; for_of_capture = (if (U64.is_gt (((bound : _ Parser_basics.parsed).parser : Parser_basics.state).functions) ((parser : Parser_basics.state).functions)) then (begin
Ast.Captures
end)
else (begin
(Parser_basics.capture_since ((body : _ Parser_basics.parsed).parser) (before))
end)); for_of_position = site } : Ast.for_of_loop) in
Ok (({ parser = (body : _ Parser_basics.parsed).parser; value = Ast.For_of (loop) } : _ Parser_basics.parsed))))
end

(* port-suspect 4 long-function: 67 lines (Roc line 341) *)
and switch_statement (parser : Parser_basics.state) : (Ast.statement Parser_basics.parsed, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 341) *)
let exception Early_return of (Ast.statement Parser_basics.parsed, Lexer.fault) result in
try
begin

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 342) *)
let before = (parser : Parser_basics.state).functions in
let onward = (match (Parser_basics.expect_punct ((Parser_basics.next_state (parser))) ("(")) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let discriminant = (match (expression (onward)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let closed = (match (Parser_basics.expect_punct ((discriminant : _ Parser_basics.parsed).parser) (")")) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let state = ref ((Parser_basics.state_inside ((match (Parser_basics.expect_punct (closed) ("{")) with Ok value -> value | Error error -> raise (Early_return (Error error)))) (Parser_basics.Switching))) in
let cases = ref (Rlist.empty) in
let statements = ref (Rlist.empty) in
let defaults = ref (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 349) *)
0) in
while (not ((Parser_basics.is_punct (!state) ("}")))) do
begin
let test = (if (Parser_basics.is_word (!state) ("case")) then (begin
let parsed = (match (expression ((Parser_basics.next_state (!state)))) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
(let evaluated_1 = (match (Parser_basics.expect_punct ((parsed : _ Parser_basics.parsed).parser) (":")) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let evaluated_2 = Ast.Matches ((parsed : _ Parser_basics.parsed).value) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed))
end)
else ((if (Parser_basics.is_word (!state) ("default")) then (begin
(if (I64.is_gt (!defaults) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 358) *)
0)) then (begin
raise (Early_return (Error ((Parser_basics.fault_here (!state) ("SyntaxError: More than one default clause in switch statement")))))
end));
defaults := (I64.plus (!defaults) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 366) *)
1));
({ parser = (match (Parser_basics.expect_punct ((Parser_basics.next_state (!state))) (":")) with Ok value -> value | Error error -> raise (Early_return (Error error))); value = Ast.Otherwise } : _ Parser_basics.parsed)
end)
else (begin
raise (Early_return (Error ((Parser_basics.fault_here (!state) (("expected `case`, `default` or `}` in a `switch`, found " ^ ((Parser_basics.token_text (((Parser_basics.current_token (!state)) : Lexer.token).kind)))))))))
end)))) in
let body = ref (Rlist.empty) in
let p = ref ((test : _ Parser_basics.parsed).parser) in
while (((not ((Parser_basics.is_punct (!p) ("}"))))) && ((((not ((Parser_basics.is_word (!p) ("case"))))) && ((not ((Parser_basics.is_word (!p) ("default")))))))) do
begin
(if (Parser_basics.is_end (!p)) then (begin
raise (Early_return (Error ((Parser_basics.fault_here (!p) ("a `switch` that never ends (expected `}`)")))))
end));
let parsed = (match (statement (!p)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
body := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 391) *)
(Rlist.append (!body) ((parsed : _ Parser_basics.parsed).value));
p := (parsed : _ Parser_basics.parsed).parser;
()
end
done;
cases := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 394) *)
(Rlist.append (!cases) (({ case_test = (test : _ Parser_basics.parsed).value; case_statements = !body } : Ast.case)));
statements := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 395) *)
(Rlist.concat (!statements) (!body));
state := !p;
()
end
done;
Ok ((let evaluated_1 = (Parser_basics.state_outside ((Parser_basics.next_state (!state))) (parser)) in
let evaluated_2 = (let evaluated_3 = (match (Scope_layout.scoping_of (!statements)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let evaluated_4 = (Parser_basics.capture_since (!state) (before)) in
(Ast.Switch { switch_discriminant = (discriminant : _ Parser_basics.parsed).value; switch_cases = !cases; switch_scoping = evaluated_3; switch_capture = evaluated_4 })) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed)))
end
with Early_return value -> value

and try_statement (parser : Parser_basics.state) : (Ast.statement Parser_basics.parsed, Lexer.fault) result =
begin
let* tried_1 = (block ((Parser_basics.next_state (parser)))) in
let tried = tried_1 in
let* handler = ((if (Parser_basics.is_word ((tried : _ Parser_basics.parsed).parser) ("catch")) then (begin
let* tried_2 = (catch_clause ((tried : _ Parser_basics.parsed).parser)) in
Ok (tried_2)
end)
else (begin
Ok (({ parser = (tried : _ Parser_basics.parsed).parser; value = Ast.Uncaught } : _ Parser_basics.parsed))
end))) in
let* finalizer = ((if (Parser_basics.is_word ((handler : _ Parser_basics.parsed).parser) ("finally")) then (begin
let* tried_3 = (block ((Parser_basics.next_state ((handler : _ Parser_basics.parsed).parser)))) in
let final_block = tried_3 in
Ok (({ parser = (final_block : _ Parser_basics.parsed).parser; value = Ast.Finally ((final_block : _ Parser_basics.parsed).value) } : _ Parser_basics.parsed))
end)
else (begin
Ok (({ parser = (handler : _ Parser_basics.parsed).parser; value = Ast.No_finally } : _ Parser_basics.parsed))
end))) in
(match ((handler : _ Parser_basics.parsed).value, (finalizer : _ Parser_basics.parsed).value) with
| (Ast.Uncaught, Ast.No_finally) -> (Error ((Parser_basics.fault_here ((finalizer : _ Parser_basics.parsed).parser) ("SyntaxError: Missing catch or finally after try"))))
| _ -> (Ok (({ parser = (finalizer : _ Parser_basics.parsed).parser; value = (Ast.Try { block = (tried : _ Parser_basics.parsed).value; handler = (handler : _ Parser_basics.parsed).value; finalizer = (finalizer : _ Parser_basics.parsed).value }) } : _ Parser_basics.parsed))))
end

(* port-suspect 4 long-function: 47 lines (Roc line 447) *)
and catch_clause (parser : Parser_basics.state) : (Ast.try_statement_handler Parser_basics.parsed, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 447) *)
let exception Early_return of (Ast.try_statement_handler Parser_basics.parsed, Lexer.fault) result in
try
begin
let site = (Parser_basics.current_position (parser)) in

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 449) *)
let before = (parser : Parser_basics.state).functions in
let onward = (Parser_basics.next_state (parser)) in
(if (Parser_basics.is_punct (onward) ("(")) then (begin
let bound = (match (pattern ((Parser_basics.next_state (onward))) (Declaring)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let closed = (match (Parser_basics.expect_punct ((bound : _ Parser_basics.parsed).parser) (")")) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let names = (Ast.pattern_names ((bound : _ Parser_basics.parsed).value)) in
(match (Scope_layout.repeated_name (names)) with
| Ok (name) -> ((raise (Early_return (Error ((Scope_layout.redeclaration (site) (name)))))))
| Error (Scope_layout.None_repeated) -> (()));
let body = (match (block (closed)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
(match ((body : _ Parser_basics.parsed).value : Ast.block).block_scoping with
| Ast.Scoped (declared) -> (begin
Rlist.iter (names) (fun name ->
begin
(if (Rlist.contains ~eq:Rstr.is_eq (declared) (name)) then (begin
raise (Early_return (Error ((Scope_layout.redeclaration (site) (name)))))
end))
end);
()
end)
| Ast.Unscoped -> (()));
Ok (({ parser = (body : _ Parser_basics.parsed).parser; value = (let evaluated_1 = Ast.Bound ((bound : _ Parser_basics.parsed).value) in
let evaluated_4 = (Parser_basics.capture_since ((body : _ Parser_basics.parsed).parser) (before)) in
(Ast.Caught { catch_parameter = evaluated_1; catch_names = names; catch_body = (body : _ Parser_basics.parsed).value; catch_capture = evaluated_4; catch_position = site })) } : _ Parser_basics.parsed))
end)
else (begin
let body = (match (block (onward)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
Ok (({ parser = (body : _ Parser_basics.parsed).parser; value = (Ast.Caught { catch_parameter = Ast.Unbound; catch_names = Rlist.empty; catch_body = (body : _ Parser_basics.parsed).value; catch_capture = ((body : _ Parser_basics.parsed).value : Ast.block).block_capture; catch_position = site }) } : _ Parser_basics.parsed))
end))
end
with Early_return value -> value

let unresolved_program_of (text : Rstr.t) : (Ast.program, Lexer.fault) result =
begin
let* tried_1 = (Lexer.tokens_of (text)) in
let tokens = tried_1 in
let* tried_2 = (Class_desugaring.class_names_in (tokens)) in
let parser = (({ tokens = tokens; token_index = 0; functions = 0; enclosing = Rlist.empty; class_names = tried_2; classes = Rlist.empty; receiver = Parser_basics.No_receiver } : Parser_basics.state)) in
let statements = (Rlist.empty) in
let rec loop_1 parser statements =
(if (not ((Parser_basics.is_end (parser)))) then (begin
let* tried_3 = (statement (parser)) in
let parsed = tried_3 in
let parser = (parsed : _ Parser_basics.parsed).parser in
let statements = (Rlist.append (statements) ((parsed : _ Parser_basics.parsed).value)) in
(loop_1 (parser) (statements))
end)
else (let* tried_4 = (Scope_layout.scope_names (Rlist.empty) (statements)) in
Ok ((let evaluated_2 = Ast.Scoped (tried_4) in
let evaluated_3 = (if (U64.is_gt ((parser : Parser_basics.state).functions) (0)) then (begin
Ast.Captures
end)
else (begin
Ast.Captures_nothing
end)) in
({ block_statements = statements; block_scoping = evaluated_2; block_capture = evaluated_3 } : Ast.block)))))
in
loop_1 parser statements
end

let program_of (text : Rstr.t) (library : Ast.library) : (Ast.program, Lexer.fault) result =
begin
let* tried_1 = (unresolved_program_of (text)) in
let unresolved = tried_1 in
Ok ((Resolve.program (unresolved) (library)))
end
