(* Generated from js/roc/AstLines.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type lines = { 
(* port-suspect 3 string-builder-declined: its field name is shared with KavaOwnershipTypes.Pass (Roc line 63) *)
out : Rstr.t; count : int }

type 'a tree_child = { parent_id : int; field : Rstr.t; printed : 'a }

type printed_spread = 
(* port-suspect 2 anonymous-record-type: named for the record add_spread takes as printed (Roc line 318) *)
{ expression : Roc_shaped_ast.expression; position : Lexer.source_position }

type printed_name = 
(* port-suspect 2 anonymous-record-type: named for the record add_name takes as printed (Roc line 775) *)
{ kind : Rstr.t; name : Rstr.t; slot : Roc_shaped_ast.slot; position : Lexer.source_position }

type printed_member = 
(* port-suspect 2 anonymous-record-type: named for the record add_member takes as printed (Roc line 1308) *)
{ kind : Rstr.t; object_ : Roc_shaped_ast.expression; name : Rstr.t; position : Lexer.source_position }

type printed_index = 
(* port-suspect 2 anonymous-record-type: named for the record add_index takes as printed (Roc line 1354) *)
{ kind : Rstr.t; object_ : Roc_shaped_ast.expression; index : Roc_shaped_ast.expression; position : Lexer.source_position }

type printed_call = 
(* port-suspect 2 anonymous-record-type: named for the record add_call takes as printed (Roc line 1400) *)
{ kind : Rstr.t; callee : Roc_shaped_ast.expression; arguments : Roc_shaped_ast.element Rlist.t; position : Lexer.source_position }

let header : Rstr.t = "kava-tree 1"

let print_attribute (({ out = out; count = count; _ } : lines) : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 108) *)
under) ~field:(field) ~printed:(parts) : lines =
begin
let line = (Rstr.join_with ((Rlist.concat ((Rlist.of_list [ "a"; (U64.to_str (under)); field ])) (parts))) ("\t")) in
({ out = (Rstr.concat (out) (((line) ^ "\n"))); count = count } : lines)
end

let print_node (({ out = out; count = count; _ } : lines) : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 101) *)
under) ~field:(field) ~printed:(kind) : lines =
begin
let line = (Rstr.join_with ((Rlist.of_list [ "n"; (U64.to_str (under)); field; kind ])) ("\t")) in
({ out = (Rstr.concat (out) (((line) ^ "\n"))); count = (U64.plus (count) (1)) } : lines)
end

let print_text (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 114) *)
under) ~field:(field) ~printed:(text) : lines =
(print_attribute (lines) ~parent_id:(under) ~field:(field) ~printed:((Rlist.of_list [ (Roc_shaped_token_lines.escaped_text (text)) ])))

let print_texts (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 120) *)
under) ~field:(field) ~printed:(texts) : lines =
begin
let lines' = (lines) in
let lines' = Rlist.fold_left (fun lines' text ->
begin
let lines' = (print_text (lines') ~parent_id:(under) ~field:(field) ~printed:(text)) in
lines'
end) lines' (texts) in
lines'
end

let print_scope (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 257) *)
under) ~field:(field) ~printed:(scoping) : lines =
(match scoping with
| Roc_shaped_ast.Scoped (names) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Scoped")) in
(print_texts (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(names))
end)
| Roc_shaped_ast.Unscoped -> ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Unscoped"))))

(* port-suspect 2 record-as-named-arguments: 18 callers, every one a literal; reads every field; tag candidates: field only "2", "3", "4", "at" (printed in the oracle: keep the strings); suggested: print_place lines ~under ~field ~line ~column (Roc line 129) *)
let print_place (lines : lines) (({ parent_id = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 129) *)
under; field = field; printed = ({ line = line; column = column; _ } : Lexer.source_position); _ } : Lexer.source_position tree_child) : Lexer.source_position tree_child) : lines =
(print_attribute (lines) ~parent_id:(under) ~field:(field) ~printed:((let evaluated_1 = (U64.to_str (line)) in
let evaluated_2 = (U64.to_str (column)) in
(Rlist.of_list [ evaluated_1; evaluated_2 ]))))

let capture_text (capture : Roc_shaped_ast.capture) : Rstr.t =
(match capture with
| Roc_shaped_ast.Captures -> ("Captures")
| Roc_shaped_ast.Captures_nothing -> ("CapturesNothing"))

let slot_parts (slot : Roc_shaped_ast.slot) : Rstr.t Rlist.t =
(match slot with
| Roc_shaped_ast.Unresolved -> ((Rlist.of_list [ "Unresolved" ]))
| Roc_shaped_ast.Local { hops = hops; index = index; _ } -> ((let evaluated_2 = (U64.to_str (hops)) in
let evaluated_3 = (U64.to_str (index)) in
(Rlist.of_list [ "Local"; evaluated_2; evaluated_3 ])))
| Roc_shaped_ast.Global (index) -> ((Rlist.of_list [ "Global"; (U64.to_str (index)) ]))
| Roc_shaped_ast.Undeclared -> ((Rlist.of_list [ "Undeclared" ])))

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; suggested: print_name lines ~under ~field ~kind ~name ~slot ~at (Roc line 784) *)
let print_name (lines : lines) (({ parent_id = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 785) *)
under; field = field; printed = ({ kind = kind; name = name; slot = slot; position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 787) *)
at; _ } : printed_name); _ } : printed_name tree_child) : printed_name tree_child) : lines =
begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:(kind))) in
let id = (lines').count in
let lines' = (print_text (lines') ~parent_id:(id) ~field:("1") ~printed:(name)) in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("2") ~printed:((slot_parts (slot)))) in
(print_place (lines') (({ parent_id = id; field = "3"; printed = at } : _ tree_child)))
end

let binary_text (operator : Roc_shaped_ast.binary_operator) : Rstr.t =
(match operator with
| Roc_shaped_ast.Add -> ("Add")
| Roc_shaped_ast.Subtract -> ("Subtract")
| Roc_shaped_ast.Multiply -> ("Multiply")
| Roc_shaped_ast.Divide -> ("Divide")
| Roc_shaped_ast.Remainder -> ("Remainder")
| Roc_shaped_ast.Power -> ("Power")
| Roc_shaped_ast.Strict_equal -> ("StrictEqual")
| Roc_shaped_ast.Strict_not_equal -> ("StrictNotEqual")
| Roc_shaped_ast.Less -> ("Less")
| Roc_shaped_ast.Less_or_equal -> ("LessOrEqual")
| Roc_shaped_ast.Greater -> ("Greater")
| Roc_shaped_ast.Greater_or_equal -> ("GreaterOrEqual")
| Roc_shaped_ast.Bit_and -> ("BitAnd")
| Roc_shaped_ast.Bit_or -> ("BitOr")
| Roc_shaped_ast.Bit_exclusive_or -> ("BitExclusiveOr")
| Roc_shaped_ast.Shift_left -> ("ShiftLeft")
| Roc_shaped_ast.Shift_right -> ("ShiftRight")
| Roc_shaped_ast.Shift_right_unsigned -> ("ShiftRightUnsigned"))

let logical_text (operator : Roc_shaped_ast.logical_operator) : Rstr.t =
(match operator with
| Roc_shaped_ast.And -> ("And")
| Roc_shaped_ast.Or -> ("Or")
| Roc_shaped_ast.Nullish -> ("Nullish"))

let assignment_parts (operator : Roc_shaped_ast.assignment_operator) : Rstr.t Rlist.t =
(match operator with
| Roc_shaped_ast.Set -> ((Rlist.of_list [ "Set" ]))
| Roc_shaped_ast.Combine (combined) -> ((Rlist.of_list [ "Combine"; (binary_text (combined)) ]))
| Roc_shaped_ast.Logically (logical) -> ((Rlist.of_list [ "Logically"; (logical_text (logical)) ])))

let unary_text (operator : Roc_shaped_ast.unary_operator) : Rstr.t =
(match operator with
| Roc_shaped_ast.Not -> ("Not")
| Roc_shaped_ast.Negate -> ("Negate")
| Roc_shaped_ast.Plus -> ("Plus")
| Roc_shaped_ast.Type_of -> ("TypeOf")
| Roc_shaped_ast.Bit_not -> ("BitNot"))

let print_numbers (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 135) *)
under) ~field:(field) ~printed:(numbers) : lines =
begin
let lines' = (lines) in
let lines' = Rlist.fold_left (fun lines' number ->
begin
let lines' = (print_attribute (lines') ~parent_id:(under) ~field:(field) ~printed:((Rlist.of_list [ (U64.to_str (number)) ]))) in
lines'
end) lines' (numbers) in
lines'
end

let binding_text (binding : Roc_shaped_ast.binding) : Rstr.t =
(match binding with
| Roc_shaped_ast.Let -> ("Let")
| Roc_shaped_ast.Const -> ("Const")
| Roc_shaped_ast.Self_name -> ("SelfName"))

let label_parts (label : Roc_shaped_ast.label) : Rstr.t Rlist.t =
(match label with
| Roc_shaped_ast.Unlabelled -> ((Rlist.of_list [ "Unlabelled" ]))
| Roc_shaped_ast.Named (number) -> ((Rlist.of_list [ "Named"; (U64.to_str (number)) ])))

(* port-suspect 2 record-as-named-arguments: 5 callers, every one a literal; reads every field; tag candidates: field only "1", "block", "body", "program" (printed in the oracle: keep the strings); suggested: print_block lines ~under ~field ~statements ~scoping ~capture (Roc line 222) *)
let rec print_block (lines : lines) (({ parent_id = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 223) *)
under; field = field; printed = ({ block_statements = statements; block_scope = scoping; block_capture = capture; _ } : Roc_shaped_ast.block); _ } : Roc_shaped_ast.block tree_child) : Roc_shaped_ast.block tree_child) : lines =
begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Block"))) in
let id = (lines').count in
let lines' = (print_statements (lines') ~parent_id:(id) ~field:("statements") ~printed:(statements)) in
let lines' = (print_scope (lines') ~parent_id:(id) ~field:("scoping") ~printed:(scoping)) in
(print_attribute (lines') ~parent_id:(id) ~field:("capture") ~printed:((Rlist.of_list [ (capture_text (capture)) ])))
end

and print_statements (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 273) *)
under) ~field:(field) ~printed:(statements) : lines =
begin
let lines' = (lines) in
let lines' = Rlist.fold_left (fun lines' statement ->
begin
let lines' = (print_statement (lines') ~parent_id:(under) ~field:(field) ~printed:(statement)) in
lines'
end) lines' (statements) in
lines'
end

(* port-suspect 4 long-function: 581 lines (Roc line 1446) *)
and print_statement (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 1446) *)
under) ~field:(field) ~printed:(statement) : lines =
(match statement with
| Roc_shaped_ast.Expression (expression) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Expression")) in
(print_expression (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(expression))
end)
| Roc_shaped_ast.Declare (binding, declarators) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Declare"))) in
let id = (lines').count in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("1") ~printed:((Rlist.of_list [ (binding_text (binding)) ]))) in
let lines' = Rlist.fold_left (fun lines' declarator ->
begin
let lines' = (print_declarator (lines') (({ parent_id = id; field = "2"; printed = declarator } : _ tree_child))) in
lines'
end) lines' (declarators) in
lines'
end)
| Roc_shaped_ast.Function_declaration (boxed, slot) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("FunctionDeclaration"))) in
let id = (lines').count in
let lines' = (print_function (lines') (({ parent_id = id; field = "1"; printed = boxed } : _ tree_child))) in
(print_attribute (lines') ~parent_id:(id) ~field:("2") ~printed:((slot_parts (slot))))
end)
| Roc_shaped_ast.If (test, consequent, alternate) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("If"))) in
let id = (lines').count in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("1") ~printed:(test)) in
let lines' = (print_statement (lines') ~parent_id:(id) ~field:("2") ~printed:(consequent)) in
(print_statement (lines') ~parent_id:(id) ~field:("3") ~printed:(alternate))
end)
| Roc_shaped_ast.While { while_test = test; while_body = body; while_order = order; while_labels = labels; _ } -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("While"))) in
let lines' = (print_node (lines') ~parent_id:((lines').count) ~field:("1") ~printed:("WhileLoop")) in
let id = (lines').count in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("test") ~printed:(test)) in
let lines' = (print_statement (lines') ~parent_id:(id) ~field:("body") ~printed:(body)) in
let order_text = (match order with
| Roc_shaped_ast.Test_first -> ("TestFirst")
| Roc_shaped_ast.Test_after -> ("TestAfter")) in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("order") ~printed:((Rlist.of_list [ order_text ]))) in
(print_numbers (lines') ~parent_id:(id) ~field:("labels") ~printed:(labels))
end)
| Roc_shaped_ast.For { for_labels = labels; for_names = names; for_init = init; for_test = test; for_update = update; for_body = body; for_capture = capture; _ } -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("For"))) in
let lines' = (print_node (lines') ~parent_id:((lines').count) ~field:("1") ~printed:("ForLoop")) in
let id = (lines').count in
let lines' = (print_numbers (lines') ~parent_id:(id) ~field:("labels") ~printed:(labels)) in
let lines' = (print_texts (lines') ~parent_id:(id) ~field:("names") ~printed:(names)) in
let lines' = (print_statement (lines') ~parent_id:(id) ~field:("init") ~printed:(init)) in
let lines' = (match test with
| Roc_shaped_ast.Tested (expression) -> (begin
let opened = (print_node (lines') ~parent_id:(id) ~field:("test") ~printed:("Tested")) in
(print_expression (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(expression))
end)
| Roc_shaped_ast.Always -> ((print_node (lines') ~parent_id:(id) ~field:("test") ~printed:("Always")))) in
let lines' = (match update with
| Roc_shaped_ast.Updated (expression) -> (begin
let opened = (print_node (lines') ~parent_id:(id) ~field:("update") ~printed:("Updated")) in
(print_expression (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(expression))
end)
| Roc_shaped_ast.No_update -> ((print_node (lines') ~parent_id:(id) ~field:("update") ~printed:("NoUpdate")))) in
let lines' = (print_statement (lines') ~parent_id:(id) ~field:("body") ~printed:(body)) in
(print_attribute (lines') ~parent_id:(id) ~field:("capture") ~printed:((Rlist.of_list [ (capture_text (capture)) ])))
end)
| Roc_shaped_ast.For_of { for_of_labels = labels; for_of_binding = binding; for_of_pattern = pattern; for_of_names = names; for_of_iterable = iterable; for_of_body = body; for_of_capture = capture; for_of_position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1704) *)
at; _ } -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("ForOf"))) in
let lines' = (print_node (lines') ~parent_id:((lines').count) ~field:("1") ~printed:("ForOfLoop")) in
let id = (lines').count in
let lines' = (print_numbers (lines') ~parent_id:(id) ~field:("labels") ~printed:(labels)) in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("binding") ~printed:((Rlist.of_list [ (binding_text (binding)) ]))) in
let lines' = (print_pattern (lines') ~parent_id:(id) ~field:("pattern") ~printed:(pattern)) in
let lines' = (print_texts (lines') ~parent_id:(id) ~field:("names") ~printed:(names)) in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("iterable") ~printed:(iterable)) in
let lines' = (print_statement (lines') ~parent_id:(id) ~field:("body") ~printed:(body)) in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("capture") ~printed:((Rlist.of_list [ (capture_text (capture)) ]))) in
(print_place (lines') (({ parent_id = id; field = "at"; printed = at } : _ tree_child)))
end)
| Roc_shaped_ast.Block_statement (inner) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("BlockStatement")) in
(print_block (opened) (({ parent_id = (opened).count; field = "1"; printed = inner } : _ tree_child)))
end)
| Roc_shaped_ast.Return (expression) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Return")) in
(print_expression (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(expression))
end)
| Roc_shaped_ast.Throw (expression, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1804) *)
at) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Throw"))) in
let id = (lines').count in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("1") ~printed:(expression)) in
(print_place (lines') (({ parent_id = id; field = "2"; printed = at } : _ tree_child)))
end)
| Roc_shaped_ast.Try { block = block; handler = handler; finalizer = finalizer; _ } -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Try"))) in
let lines' = (print_node (lines') ~parent_id:((lines').count) ~field:("1") ~printed:("TryStatement")) in
let id = (lines').count in
let lines' = (print_block (lines') (({ parent_id = id; field = "block"; printed = block } : _ tree_child))) in
let lines' = (match handler with
| Roc_shaped_ast.Caught (clause) -> (begin
let opened = (print_node (lines') ~parent_id:(id) ~field:("handler") ~printed:("Caught")) in
(print_catch_clause (opened) (({ parent_id = (opened).count; field = "1"; printed = clause } : _ tree_child)))
end)
| Roc_shaped_ast.Uncaught -> ((print_node (lines') ~parent_id:(id) ~field:("handler") ~printed:("Uncaught")))) in
(match finalizer with
| Some (finally_block) -> (begin
let opened = (print_node (lines') ~parent_id:(id) ~field:("finalizer") ~printed:("Finally")) in
(print_block (opened) (({ parent_id = (opened).count; field = "1"; printed = finally_block } : _ tree_child)))
end)
| None -> ((print_node (lines') ~parent_id:(id) ~field:("finalizer") ~printed:("NoFinally"))))
end)
| Roc_shaped_ast.Switch { switch_discriminant = discriminant; switch_cases = cases; switch_scope = scoping; switch_capture = capture; _ } -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Switch"))) in
let lines' = (print_node (lines') ~parent_id:((lines').count) ~field:("1") ~printed:("SwitchStatement")) in
let id = (lines').count in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("discriminant") ~printed:(discriminant)) in
let lines' = Rlist.fold_left (fun lines' ({ case_test = test; case_statements = statements; _ } : Roc_shaped_ast.case) ->
begin
let lines' = (print_node (lines') ~parent_id:(id) ~field:("cases") ~printed:("Case")) in
let case_id = (lines').count in
let lines' = (match test with
| Some (expression) -> (begin
let opened = (print_node (lines') ~parent_id:(case_id) ~field:("test") ~printed:("Matches")) in
(print_expression (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(expression))
end)
| None -> ((print_node (lines') ~parent_id:(case_id) ~field:("test") ~printed:("Otherwise")))) in
let lines' = (print_statements (lines') ~parent_id:(case_id) ~field:("statements") ~printed:(statements)) in
lines'
end) lines' (cases) in
let lines' = (print_scope (lines') ~parent_id:(id) ~field:("scoping") ~printed:(scoping)) in
(print_attribute (lines') ~parent_id:(id) ~field:("capture") ~printed:((Rlist.of_list [ (capture_text (capture)) ])))
end)
| Roc_shaped_ast.Break (label) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Break")) in
(print_attribute (opened) ~parent_id:((opened).count) ~field:("1") ~printed:((label_parts (label))))
end)
| Roc_shaped_ast.Continue (label) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Continue")) in
(print_attribute (opened) ~parent_id:((opened).count) ~field:("1") ~printed:((label_parts (label))))
end)
| Roc_shaped_ast.Labelled (number, inner) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Labelled"))) in
let id = (lines').count in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("1") ~printed:((Rlist.of_list [ (U64.to_str (number)) ]))) in
(print_statement (lines') ~parent_id:(id) ~field:("2") ~printed:(inner))
end)
| Roc_shaped_ast.Empty -> ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Empty"))))

(* port-suspect 4 long-function: 71 lines (Roc line 2029) *)

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; tag candidates: field only "1" (printed in the oracle: keep the strings); suggested: print_catch_clause lines ~under ~field ~parameter ~names ~body ~capture ~at (Roc line 2031) *)
and print_catch_clause (lines : lines) (({ parent_id = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 2032) *)
under; field = field; printed = ({ catch_parameter = parameter; catch_names = names; catch_body = body; catch_capture = capture; catch_position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 2034) *)
at; _ } : Roc_shaped_ast.catch_clause); _ } : Roc_shaped_ast.catch_clause tree_child) : Roc_shaped_ast.catch_clause tree_child) : lines =
begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("CatchClause"))) in
let id = (lines').count in
let lines' = (match parameter with
| Some (bound) -> (begin
let opened = (print_node (lines') ~parent_id:(id) ~field:("parameter") ~printed:("Bound")) in
(print_pattern (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(bound))
end)
| None -> ((print_node (lines') ~parent_id:(id) ~field:("parameter") ~printed:("Unbound")))) in
let lines' = (print_texts (lines') ~parent_id:(id) ~field:("names") ~printed:(names)) in
let lines' = (print_block (lines') (({ parent_id = id; field = "body"; printed = body } : _ tree_child))) in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("capture") ~printed:((Rlist.of_list [ (capture_text (capture)) ]))) in
(print_place (lines') (({ parent_id = id; field = "at"; printed = at } : _ tree_child)))
end

(* port-suspect 4 long-function: 111 lines (Roc line 608) *)
and print_pattern (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 608) *)
under) ~field:(field) ~printed:(pattern) : lines =
(match pattern with
| Roc_shaped_ast.Leaf (target) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Leaf")) in
(print_target (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(target))
end)
| Roc_shaped_ast.Array_pattern (items, rest) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("ArrayPattern"))) in
let id = (lines').count in
let lines' = Rlist.fold_left (fun lines' item ->
begin
let lines' = (match item with
| Roc_shaped_ast.Hole -> ((print_node (lines') ~parent_id:(id) ~field:("1") ~printed:("Hole")))
| Roc_shaped_ast.Item (inner, default) -> (begin
let item' = ((print_node (lines') ~parent_id:(id) ~field:("1") ~printed:("Item"))) in
let item_id = (item').count in
let item' = (print_pattern (item') ~parent_id:(item_id) ~field:("1") ~printed:(inner)) in
(print_default (item') ~parent_id:(item_id) ~field:("2") ~printed:(default))
end)) in
lines'
end) lines' (items) in
(print_rest (lines') ~parent_id:(id) ~field:("2") ~printed:(rest))
end)
| Roc_shaped_ast.Object_pattern (properties, rest) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("ObjectPattern"))) in
let id = (lines').count in
let lines' = Rlist.fold_left (fun lines' ({ property_pattern_key = key; property_pattern_pattern = inner; property_pattern_default = default; _ } : Roc_shaped_ast.property_pattern) ->
begin
let lines' = (print_node (lines') ~parent_id:(id) ~field:("1") ~printed:("PropertyPattern")) in
let property_id = (lines').count in
let lines' = (print_text (lines') ~parent_id:(property_id) ~field:("key") ~printed:(key)) in
let lines' = (print_pattern (lines') ~parent_id:(property_id) ~field:("pattern") ~printed:(inner)) in
let lines' = (print_default (lines') ~parent_id:(property_id) ~field:("default") ~printed:(default)) in
lines'
end) lines' (properties) in
(print_rest (lines') ~parent_id:(id) ~field:("2") ~printed:(rest))
end))

and print_default (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 576) *)
under) ~field:(field) ~printed:(default) : lines =
(match default with
| Roc_shaped_ast.Defaulted (expression) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Defaulted")) in
(print_expression (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(expression))
end)
| Roc_shaped_ast.No_default -> ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("NoDefault"))))

(* port-suspect 4 long-function: 483 lines (Roc line 821) *)
and print_expression (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 821) *)
under) ~field:(field) ~printed:(expression) : lines =
(match expression with
| Roc_shaped_ast.Number (number, spelling) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Number"))) in
let id = (lines').count in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("1") ~printed:((Rlist.of_list [ (Roc_shaped_token_lines.f64_bits (number)) ]))) in
(print_attribute (lines') ~parent_id:(id) ~field:("2") ~printed:((Rlist.of_list [ (Roc_shaped_token_lines.spelling_text (spelling)) ])))
end)
| Roc_shaped_ast.Text (text) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Text")) in
(print_text (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(text))
end)
| Roc_shaped_ast.Template (pieces, substitutions, places) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Template"))) in
let id = (lines').count in
let lines' = (print_texts (lines') ~parent_id:(id) ~field:("1") ~printed:(pieces)) in
let lines' = (print_expressions (lines') ~parent_id:(id) ~field:("2") ~printed:(substitutions)) in
let lines' = Rlist.fold_left (fun lines' place ->
begin
let lines' = (print_place (lines') (({ parent_id = id; field = "3"; printed = place } : _ tree_child))) in
lines'
end) lines' (places) in
lines'
end)
| Roc_shaped_ast.Boolean (truth) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Boolean")) in
let truth_text = (if truth then (begin
"True"
end)
else (begin
"False"
end)) in
(print_attribute (opened) ~parent_id:((opened).count) ~field:("1") ~printed:((Rlist.of_list [ truth_text ])))
end)
| Roc_shaped_ast.Null -> ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Null")))
| Roc_shaped_ast.Undefined -> ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Undefined")))
| Roc_shaped_ast.Name (name, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 902) *)
at) -> ((print_name (lines) (({ parent_id = under; field = field; printed = ({ kind = "Name"; name = name; slot = slot; position = at } : printed_name) } : _ tree_child))))
| Roc_shaped_ast.Array_lit (items, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 910) *)
at) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("ArrayLit"))) in
let id = (lines').count in
let lines' = (print_elements (lines') ~parent_id:(id) ~field:("1") ~printed:(items)) in
(print_place (lines') (({ parent_id = id; field = "2"; printed = at } : _ tree_child)))
end)
| Roc_shaped_ast.Object_lit (parts) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("ObjectLit")) in
(print_object_parts (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(parts))
end)
| Roc_shaped_ast.Unary (operator, operand, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 941) *)
at) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Unary"))) in
let id = (lines').count in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("1") ~printed:((Rlist.of_list [ (unary_text (operator)) ]))) in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("2") ~printed:(operand)) in
(print_place (lines') (({ parent_id = id; field = "3"; printed = at } : _ tree_child)))
end)
| Roc_shaped_ast.Binary (operator, left, right, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 969) *)
at) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Binary"))) in
let id = (lines').count in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("1") ~printed:((Rlist.of_list [ (binary_text (operator)) ]))) in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("2") ~printed:(left)) in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("3") ~printed:(right)) in
(print_place (lines') (({ parent_id = id; field = "4"; printed = at } : _ tree_child)))
end)
| Roc_shaped_ast.Logical (operator, left, right) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Logical"))) in
let id = (lines').count in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("1") ~printed:((Rlist.of_list [ (logical_text (operator)) ]))) in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("2") ~printed:(left)) in
(print_expression (lines') ~parent_id:(id) ~field:("3") ~printed:(right))
end)
| Roc_shaped_ast.Conditional (test, consequent, alternate) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Conditional"))) in
let id = (lines').count in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("1") ~printed:(test)) in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("2") ~printed:(consequent)) in
(print_expression (lines') ~parent_id:(id) ~field:("3") ~printed:(alternate))
end)
| Roc_shaped_ast.Assign (written, operator, assigned, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1061) *)
at) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Assign"))) in
let id = (lines').count in
let lines' = (print_target (lines') ~parent_id:(id) ~field:("1") ~printed:(written)) in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("2") ~printed:((assignment_parts (operator)))) in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("3") ~printed:(assigned)) in
(print_place (lines') (({ parent_id = id; field = "4"; printed = at } : _ tree_child)))
end)
| Roc_shaped_ast.Update (written, step, fixity, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1097) *)
at) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Update"))) in
let id = (lines').count in
let lines' = (print_target (lines') ~parent_id:(id) ~field:("1") ~printed:(written)) in
let step_text = (match step with
| Roc_shaped_ast.Increment -> ("Increment")
| Roc_shaped_ast.Decrement -> ("Decrement")) in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("2") ~printed:((Rlist.of_list [ step_text ]))) in
let fixity_text = (match fixity with
| Roc_shaped_ast.Prefix -> ("Prefix")
| Roc_shaped_ast.Postfix -> ("Postfix")) in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("3") ~printed:((Rlist.of_list [ fixity_text ]))) in
(print_place (lines') (({ parent_id = id; field = "4"; printed = at } : _ tree_child)))
end)
| Roc_shaped_ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1141) *)
object_, name, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1141) *)
at) -> ((print_member (lines) (({ parent_id = under; field = field; printed = ({ kind = "Member"; object_ = object_; name = name; position = at } : printed_member) } : _ tree_child))))
| Roc_shaped_ast.Index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1149) *)
object_, index, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1149) *)
at) -> ((print_index (lines) (({ parent_id = under; field = field; printed = ({ kind = "Index"; object_ = object_; index = index; position = at } : printed_index) } : _ tree_child))))
| Roc_shaped_ast.Call (callee, arguments, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1157) *)
at) -> ((print_call (lines) (({ parent_id = under; field = field; printed = ({ kind = "Call"; callee = callee; arguments = arguments; position = at } : printed_call) } : _ tree_child))))
| Roc_shaped_ast.Optional_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1165) *)
object_, name, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1165) *)
at) -> ((print_member (lines) (({ parent_id = under; field = field; printed = ({ kind = "OptionalMember"; object_ = object_; name = name; position = at } : printed_member) } : _ tree_child))))
| Roc_shaped_ast.Optional_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1173) *)
object_, index, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1173) *)
at) -> ((print_index (lines) (({ parent_id = under; field = field; printed = ({ kind = "OptionalIndex"; object_ = object_; index = index; position = at } : printed_index) } : _ tree_child))))
| Roc_shaped_ast.Optional_call (callee, arguments, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1181) *)
at) -> ((print_call (lines) (({ parent_id = under; field = field; printed = ({ kind = "OptionalCall"; callee = callee; arguments = arguments; position = at } : printed_call) } : _ tree_child))))
| Roc_shaped_ast.Chain (inner) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Chain")) in
(print_expression (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(inner))
end)
| Roc_shaped_ast.Function (boxed) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Function")) in
(print_function (opened) (({ parent_id = (opened).count; field = "1"; printed = boxed } : _ tree_child)))
end)
| Roc_shaped_ast.Destructure (written, assigned, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1211) *)
at) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Destructure"))) in
let id = (lines').count in
let lines' = (print_pattern (lines') ~parent_id:(id) ~field:("1") ~printed:(written)) in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("2") ~printed:(assigned)) in
(print_place (lines') (({ parent_id = id; field = "3"; printed = at } : _ tree_child)))
end)
| Roc_shaped_ast.New (callee, arguments, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1239) *)
at) -> ((print_call (lines) (({ parent_id = under; field = field; printed = ({ kind = "New"; callee = callee; arguments = arguments; position = at } : printed_call) } : _ tree_child))))
| Roc_shaped_ast.Instance (classes, methods) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Instance"))) in
let id = (lines').count in
let lines' = (print_texts (lines') ~parent_id:(id) ~field:("1") ~printed:(classes)) in
(print_expression (lines') ~parent_id:(id) ~field:("2") ~printed:(methods))
end)
| Roc_shaped_ast.Instance_of (tested, 
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 1267) *)
class_, name, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1267) *)
at) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("InstanceOf"))) in
let id = (lines').count in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("1") ~printed:(tested)) in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("2") ~printed:(class_)) in
let lines' = (print_text (lines') ~parent_id:(id) ~field:("3") ~printed:(name)) in
(print_place (lines') (({ parent_id = id; field = "4"; printed = at } : _ tree_child)))
end))

(* port-suspect 2 record-as-named-arguments: 3 callers, every one a literal; reads every field; suggested: print_call lines ~under ~field ~kind ~callee ~arguments ~at (Roc line 1409) *)
and print_call (lines : lines) (({ parent_id = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 1410) *)
under; field = field; printed = ({ kind = kind; callee = callee; arguments = arguments; position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1412) *)
at; _ } : printed_call); _ } : printed_call tree_child) : printed_call tree_child) : lines =
begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:(kind))) in
let id = (lines').count in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("1") ~printed:(callee)) in
let lines' = (print_elements (lines') ~parent_id:(id) ~field:("2") ~printed:(arguments)) in
(print_place (lines') (({ parent_id = id; field = "3"; printed = at } : _ tree_child)))
end

and print_elements (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 291) *)
under) ~field:(field) ~printed:(elements) : lines =
begin
let lines' = (lines) in
let lines' = Rlist.fold_left (fun lines' element ->
begin
let lines' = (match element with
| Roc_shaped_ast.Single (expression) -> (begin
let opened = (print_node (lines') ~parent_id:(under) ~field:(field) ~printed:("Single")) in
(print_expression (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(expression))
end)
| Roc_shaped_ast.Spread (expression, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 306) *)
at) -> ((print_spread (lines') (({ parent_id = under; field = field; printed = ({ expression = expression; position = at } : printed_spread) } : _ tree_child))))) in
lines'
end) lines' (elements) in
lines'
end

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; suggested: print_spread lines ~under ~field ~expression ~at (Roc line 320) *)
and print_spread (lines : lines) (({ parent_id = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 320) *)
under; field = field; printed = ({ expression = expression; position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 320) *)
at; _ } : printed_spread); _ } : printed_spread tree_child) : printed_spread tree_child) : lines =
begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Spread"))) in
let id = (lines').count in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("1") ~printed:(expression)) in
(print_place (lines') (({ parent_id = id; field = "2"; printed = at } : _ tree_child)))
end

and print_expressions (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 282) *)
under) ~field:(field) ~printed:(expressions) : lines =
begin
let lines' = (lines) in
let lines' = Rlist.fold_left (fun lines' expression ->
begin
let lines' = (print_expression (lines') ~parent_id:(under) ~field:(field) ~printed:(expression)) in
lines'
end) lines' (expressions) in
lines'
end

(* port-suspect 4 long-function: 89 lines (Roc line 384) *)

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; tag candidates: field only "1" (printed in the oracle: keep the strings); suggested: print_function lines ~under ~field ~name ~parameters ~binding ~names ~statements ~capture ~form ~at (Roc line 386) *)
and print_function (lines : lines) (({ parent_id = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 387) *)
under; field = field; printed = ({ function_name = name; function_parameters = parameters; function_binding = binding; function_names = names; function_statements = statements; function_capture = capture; function_form = form; function_position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 397) *)
at; _ } : Roc_shaped_ast.function_definition); _ } : Roc_shaped_ast.function_definition tree_child) : Roc_shaped_ast.function_definition tree_child) : lines =
begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("FunctionDefinition"))) in
let id = (lines').count in
let lines' = (print_text (lines') ~parent_id:(id) ~field:("name") ~printed:(name)) in
let lines' = (print_texts (lines') ~parent_id:(id) ~field:("parameters") ~printed:(parameters)) in
let lines' = (print_parameter_binding (lines') ~parent_id:(id) ~field:("binding") ~printed:(binding)) in
let lines' = (print_texts (lines') ~parent_id:(id) ~field:("names") ~printed:(names)) in
let lines' = (print_statements (lines') ~parent_id:(id) ~field:("statements") ~printed:(statements)) in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("capture") ~printed:((Rlist.of_list [ (capture_text (capture)) ]))) in
let form_text = (match form with
| Roc_shaped_ast.Ordinary -> ("Ordinary")
| Roc_shaped_ast.Makes_instances -> ("MakesInstances")
| Roc_shaped_ast.Method -> ("Method")) in
let lines' = (print_attribute (lines') ~parent_id:(id) ~field:("form") ~printed:((Rlist.of_list [ form_text ]))) in
(print_place (lines') (({ parent_id = id; field = "at"; printed = at } : _ tree_child)))
end

(* port-suspect 4 long-function: 42 lines (Roc line 475) *)
and print_parameter_binding (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 475) *)
under) ~field:(field) ~printed:(binding) : lines =
(match binding with
| Roc_shaped_ast.Plain -> ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Plain")))
| Roc_shaped_ast.Patterned { items = items; rest = rest; _ } -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Patterned"))) in
let id = (lines').count in
let lines' = Rlist.fold_left (fun lines' ({ parameter_pattern = pattern; parameter_default = default; _ } : Roc_shaped_ast.parameter) ->
begin
let lines' = (print_node (lines') ~parent_id:(id) ~field:("items") ~printed:("Parameter")) in
let item_id = (lines').count in
let lines' = (print_pattern (lines') ~parent_id:(item_id) ~field:("pattern") ~printed:(pattern)) in
let lines' = (print_default (lines') ~parent_id:(item_id) ~field:("default") ~printed:(default)) in
lines'
end) lines' (items) in
(print_rest (lines') ~parent_id:(id) ~field:("rest") ~printed:(rest))
end))

and print_rest (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 592) *)
under) ~field:(field) ~printed:(rest) : lines =
(match rest with
| Roc_shaped_ast.Rest_of (inner) -> (begin
let opened = (print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("RestOf")) in
(print_pattern (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(inner))
end)
| Roc_shaped_ast.No_rest -> ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("NoRest"))))

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; suggested: print_index lines ~under ~field ~kind ~object ~index ~at (Roc line 1363) *)
and print_index (lines : lines) (({ parent_id = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 1364) *)
under; field = field; printed = ({ kind = kind; object_ = 
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1366) *)
object_; index = index; position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1366) *)
at; _ } : printed_index); _ } : printed_index tree_child) : printed_index tree_child) : lines =
begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:(kind))) in
let id = (lines').count in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("1") ~printed:(object_)) in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("2") ~printed:(index)) in
(print_place (lines') (({ parent_id = id; field = "3"; printed = at } : _ tree_child)))
end

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; suggested: print_member lines ~under ~field ~kind ~object ~name ~at (Roc line 1317) *)
and print_member (lines : lines) (({ parent_id = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 1318) *)
under; field = field; printed = ({ kind = kind; object_ = 
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1320) *)
object_; name = name; position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1320) *)
at; _ } : printed_member); _ } : printed_member tree_child) : printed_member tree_child) : lines =
begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:(kind))) in
let id = (lines').count in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("1") ~printed:(object_)) in
let lines' = (print_text (lines') ~parent_id:(id) ~field:("2") ~printed:(name)) in
(print_place (lines') (({ parent_id = id; field = "3"; printed = at } : _ tree_child)))
end

and print_object_parts (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 342) *)
under) ~field:(field) ~printed:(parts) : lines =
begin
let lines' = (lines) in
let lines' = Rlist.fold_left (fun lines' part ->
begin
let lines' = (match part with
| Roc_shaped_ast.Field { property_key = key; property_value = value; _ } -> (begin
let field' = ((print_node (lines') ~parent_id:(under) ~field:(field) ~printed:("Field"))) in
let field' = (print_node (field') ~parent_id:((field').count) ~field:("1") ~printed:("Property")) in
let id = (field').count in
let field' = (print_text (field') ~parent_id:(id) ~field:("key") ~printed:(key)) in
(print_expression (field') ~parent_id:(id) ~field:("value") ~printed:(value))
end)
| Roc_shaped_ast.Object_spread (expression, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 374) *)
at) -> ((print_spread (lines') (({ parent_id = under; field = field; printed = ({ expression = expression; position = at } : printed_spread) } : _ tree_child))))) in
lines'
end) lines' (parts) in
lines'
end

(* port-suspect 4 long-function: 50 lines (Roc line 721) *)
and print_target (lines : lines) ~parent_id:(
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 721) *)
under) ~field:(field) ~printed:(target) : lines =
(match target with
| Roc_shaped_ast.To_name (name, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 722) *)
at) -> ((print_name (lines) (({ parent_id = under; field = field; printed = ({ kind = "ToName"; name = name; slot = slot; position = at } : printed_name) } : _ tree_child))))
| Roc_shaped_ast.To_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 730) *)
object_, name) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("ToMember"))) in
let id = (lines').count in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("1") ~printed:(object_)) in
(print_text (lines') ~parent_id:(id) ~field:("2") ~printed:(name))
end)
| Roc_shaped_ast.To_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 750) *)
object_, index) -> (begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("ToIndex"))) in
let id = (lines').count in
let lines' = (print_expression (lines') ~parent_id:(id) ~field:("1") ~printed:(object_)) in
(print_expression (lines') ~parent_id:(id) ~field:("2") ~printed:(index))
end))

(* port-suspect 4 long-function: 55 lines (Roc line 519) *)

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; tag candidates: field only "2" (printed in the oracle: keep the strings); suggested: print_declarator lines ~under ~field ~pattern ~init ~at (Roc line 521) *)
and print_declarator (lines : lines) (({ parent_id = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 522) *)
under; field = field; printed = ({ declarator_pattern = pattern; declarator_init = init; declarator_position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 524) *)
at; _ } : Roc_shaped_ast.declarator); _ } : Roc_shaped_ast.declarator tree_child) : Roc_shaped_ast.declarator tree_child) : lines =
begin
let lines' = ((print_node (lines) ~parent_id:(under) ~field:(field) ~printed:("Declarator"))) in
let id = (lines').count in
let lines' = (print_pattern (lines') ~parent_id:(id) ~field:("pattern") ~printed:(pattern)) in
let lines' = (match init with
| Roc_shaped_ast.Initialized (expression) -> (begin
let opened = (print_node (lines') ~parent_id:(id) ~field:("init") ~printed:("Initialized")) in
(print_expression (opened) ~parent_id:((opened).count) ~field:("1") ~printed:(expression))
end)
| Roc_shaped_ast.Uninitialized -> ((print_node (lines') ~parent_id:(id) ~field:("init") ~printed:("Uninitialized")))) in
(print_place (lines') (({ parent_id = id; field = "at"; printed = at } : _ tree_child)))
end

let lines_of (parsed : (Roc_shaped_ast.program, Lexer.fault) result) : Rstr.t =
(match parsed with
| Ok (program) -> (begin
let start = ({ out = ((header) ^ "\n"); count = 0 } : lines) in
((print_block (start) (({ parent_id = 0; field = "program"; printed = program } : _ tree_child)))).out
end)
| Error (fault) -> ((Rstr.concat (((header) ^ "\n")) ((Roc_shaped_token_lines.fault_line (fault))))))

let resolved_lines (text : Rstr.t) : Rstr.t =
(lines_of ((Roc_shaped_parser.program_of (text) (Roc_shaped_ast.Core))))
