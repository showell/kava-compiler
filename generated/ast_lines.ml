(* Generated from js/roc/AstLines.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type lines = { out : Rstr.t; count : int }

type 'a at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 67) *)
{ 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 68) *)
under : int; field : Rstr.t; printed : 'a }

type printed_spread = 
(* port-suspect 2 anonymous-record-type: named for the record add_spread takes as printed (Roc line 318) *)
{ expression : Ast.expression; position : Ast.source_position }

type printed_name = 
(* port-suspect 2 anonymous-record-type: named for the record add_name takes as printed (Roc line 775) *)
{ kind : Rstr.t; name : Rstr.t; slot : Ast.slot; position : Ast.source_position }

type printed_member = 
(* port-suspect 2 anonymous-record-type: named for the record add_member takes as printed (Roc line 1308) *)
{ kind : Rstr.t; object_ : Ast.expression; name : Rstr.t; position : Ast.source_position }

type printed_index = 
(* port-suspect 2 anonymous-record-type: named for the record add_index takes as printed (Roc line 1354) *)
{ kind : Rstr.t; object_ : Ast.expression; index : Ast.expression; position : Ast.source_position }

type printed_call = 
(* port-suspect 2 anonymous-record-type: named for the record add_call takes as printed (Roc line 1400) *)
{ kind : Rstr.t; callee : Ast.expression; arguments : Ast.element Rlist.t; position : Ast.source_position }

let header : Rstr.t = "kava-tree 1"

(* port-suspect 2 record-as-named-arguments: 27 callers, not all literals; reads every field; suggested: lines_with_attribute ~out ~count at (Roc line 108) *)

(* port-suspect 2 record-as-named-arguments: 27 callers, every one a literal; reads every field; suggested: lines_with_attribute lines ~under ~field ~printed (Roc line 108) *)
let lines_with_attribute (({ out = out; count = count; _ } : lines) : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 108) *)
under; field = field; printed = parts; _ } : Rstr.t Rlist.t at) : Rstr.t Rlist.t at) : lines =
begin
let line = (Rstr.join_with ((Rlist.concat ((Rlist.of_list [ "a"; (U64.to_str (under)); field ])) (parts))) ("\t")) in
({ out = (Rstr.concat (out) (((line) ^ "\n"))); count = count } : lines)
end

(* port-suspect 2 record-as-named-arguments: 84 callers, not all literals; reads every field; suggested: lines_with_node ~out ~count at (Roc line 101) *)

(* port-suspect 2 record-as-named-arguments: 84 callers, every one a literal; reads every field; suggested: lines_with_node lines ~under ~field ~printed (Roc line 101) *)
let lines_with_node (({ out = out; count = count; _ } : lines) : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 101) *)
under; field = field; printed = kind; _ } : Rstr.t at) : Rstr.t at) : lines =
begin
let line = (Rstr.join_with ((Rlist.of_list [ "n"; (U64.to_str (under)); field; kind ])) ("\t")) in
(let evaluated_1 = (Rstr.concat (out) (((line) ^ "\n"))) in
let evaluated_2 = (U64.plus (count) (1)) in
({ out = evaluated_1; count = evaluated_2 } : lines))
end

(* port-suspect 2 record-as-named-arguments: 9 callers, every one a literal; reads every field; suggested: lines_with_text lines ~under ~field ~printed (Roc line 114) *)
let lines_with_text (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 114) *)
under; field = field; printed = text; _ } : Rstr.t at) : Rstr.t at) : lines =
(lines_with_attribute (lines) (({ under = under; field = field; printed = (Rlist.of_list [ (Token_lines.escaped_text (text)) ]) } : _ at)))

(* port-suspect 2 record-as-named-arguments: 8 callers, every one a literal; reads every field; tag candidates: field only "1", "names", "parameters"; suggested: lines_with_texts lines ~under ~field ~printed (Roc line 120) *)
let lines_with_texts (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 120) *)
under; field = field; printed = texts; _ } : Rstr.t Rlist.t at) : Rstr.t Rlist.t at) : lines =
begin
let lines = (lines) in
let lines = Rlist.fold_left (fun lines text ->
begin
let lines = (lines_with_text (lines) (({ under = under; field = field; printed = text } : _ at))) in
lines
end) lines (texts) in
lines
end

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; tag candidates: field only "scoping"; suggested: lines_with_scoping lines ~under ~field ~printed (Roc line 257) *)
let lines_with_scoping (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 257) *)
under; field = field; printed = scoping; _ } : Ast.scoping at) : Ast.scoping at) : lines =
(match scoping with
| Ast.Scoped (names) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "Scoped" } : _ at))) in
(lines_with_texts (opened) (({ under = (opened).count; field = "1"; printed = names } : _ at)))
end)
| Ast.Unscoped -> ((lines_with_node (lines) (({ under = under; field = field; printed = "Unscoped" } : _ at)))))

(* port-suspect 2 record-as-named-arguments: 18 callers, every one a literal; reads every field; tag candidates: field only "2", "3", "4", "at"; suggested: lines_with_place lines ~under ~field ~line ~column (Roc line 129) *)
let lines_with_place (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 129) *)
under; field = field; printed = ({ line = line; column = column; _ } : Ast.source_position); _ } : Ast.source_position at) : Ast.source_position at) : lines =
(lines_with_attribute (lines) (({ under = under; field = field; printed = (let evaluated_1 = (U64.to_str (line)) in
let evaluated_2 = (U64.to_str (column)) in
(Rlist.of_list [ evaluated_1; evaluated_2 ])) } : _ at)))

let capture_text (capture : Ast.capture) : Rstr.t =
(match capture with
| Ast.Captures -> ("Captures")
| Ast.Captures_nothing -> ("CapturesNothing"))

let slot_parts (slot : Ast.slot) : Rstr.t Rlist.t =
(match slot with
| Ast.Unresolved -> ((Rlist.of_list [ "Unresolved" ]))
| Ast.Local { hops = hops; index = index; _ } -> ((let evaluated_2 = (U64.to_str (hops)) in
let evaluated_3 = (U64.to_str (index)) in
(Rlist.of_list [ "Local"; evaluated_2; evaluated_3 ])))
| Ast.Global (index) -> ((Rlist.of_list [ "Global"; (U64.to_str (index)) ]))
| Ast.Undeclared -> ((Rlist.of_list [ "Undeclared" ])))

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; suggested: lines_with_name lines ~under ~field ~kind ~name ~slot ~at (Roc line 784) *)
let lines_with_name (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 785) *)
under; field = field; printed = ({ kind = kind; name = name; slot = slot; position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 787) *)
at; _ } : printed_name); _ } : printed_name at) : printed_name at) : lines =
begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = kind } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_text (lines) (({ under = id; field = "1"; printed = name } : _ at))) in
let lines = (lines_with_attribute (lines) (({ under = id; field = "2"; printed = (slot_parts (slot)) } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "3"; printed = at } : _ at)))
end

let binary_text (operator : Ast.binary_operator) : Rstr.t =
(match operator with
| Ast.Add -> ("Add")
| Ast.Subtract -> ("Subtract")
| Ast.Multiply -> ("Multiply")
| Ast.Divide -> ("Divide")
| Ast.Remainder -> ("Remainder")
| Ast.Power -> ("Power")
| Ast.Strict_equal -> ("StrictEqual")
| Ast.Strict_not_equal -> ("StrictNotEqual")
| Ast.Less -> ("Less")
| Ast.Less_or_equal -> ("LessOrEqual")
| Ast.Greater -> ("Greater")
| Ast.Greater_or_equal -> ("GreaterOrEqual")
| Ast.Bit_and -> ("BitAnd")
| Ast.Bit_or -> ("BitOr")
| Ast.Bit_exclusive_or -> ("BitExclusiveOr")
| Ast.Shift_left -> ("ShiftLeft")
| Ast.Shift_right -> ("ShiftRight")
| Ast.Shift_right_unsigned -> ("ShiftRightUnsigned"))

let logical_text (operator : Ast.logical_operator) : Rstr.t =
(match operator with
| Ast.And -> ("And")
| Ast.Or -> ("Or")
| Ast.Nullish -> ("Nullish"))

let assignment_parts (operator : Ast.assignment_operator) : Rstr.t Rlist.t =
(match operator with
| Ast.Set -> ((Rlist.of_list [ "Set" ]))
| Ast.Combine (combined) -> ((Rlist.of_list [ "Combine"; (binary_text (combined)) ]))
| Ast.Logically (logical) -> ((Rlist.of_list [ "Logically"; (logical_text (logical)) ])))

let unary_text (operator : Ast.unary_operator) : Rstr.t =
(match operator with
| Ast.Not -> ("Not")
| Ast.Negate -> ("Negate")
| Ast.Plus -> ("Plus")
| Ast.Type_of -> ("TypeOf")
| Ast.Bit_not -> ("BitNot"))

(* port-suspect 2 record-as-named-arguments: 3 callers, every one a literal; reads every field; tag candidates: field only "labels"; suggested: lines_with_numbers lines ~under ~field ~printed (Roc line 135) *)
let lines_with_numbers (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 135) *)
under; field = field; printed = numbers; _ } : int Rlist.t at) : int Rlist.t at) : lines =
begin
let lines = (lines) in
let lines = Rlist.fold_left (fun lines number ->
begin
let lines = (lines_with_attribute (lines) (({ under = under; field = field; printed = (Rlist.of_list [ (U64.to_str (number)) ]) } : _ at))) in
lines
end) lines (numbers) in
lines
end

let binding_text (binding : Ast.binding) : Rstr.t =
(match binding with
| Ast.Let -> ("Let")
| Ast.Const -> ("Const")
| Ast.Self_name -> ("SelfName"))

let label_parts (label : Ast.label) : Rstr.t Rlist.t =
(match label with
| Ast.Unlabelled -> ((Rlist.of_list [ "Unlabelled" ]))
| Ast.Named (number) -> ((Rlist.of_list [ "Named"; (U64.to_str (number)) ])))

(* port-suspect 2 record-as-named-arguments: 5 callers, every one a literal; reads every field; tag candidates: field only "1", "block", "body", "program"; suggested: lines_with_block lines ~under ~field ~statements ~scoping ~capture (Roc line 222) *)
let rec lines_with_block (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 223) *)
under; field = field; printed = ({ block_statements = statements; block_scoping = scoping; block_capture = capture; _ } : Ast.block); _ } : Ast.block at) : Ast.block at) : lines =
begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Block" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_statements (lines) (({ under = id; field = "statements"; printed = statements } : _ at))) in
let lines = (lines_with_scoping (lines) (({ under = id; field = "scoping"; printed = scoping } : _ at))) in
(lines_with_attribute (lines) (({ under = id; field = "capture"; printed = (Rlist.of_list [ (capture_text (capture)) ]) } : _ at)))
end

(* port-suspect 2 record-as-named-arguments: 3 callers, every one a literal; reads every field; tag candidates: field only "statements"; suggested: lines_with_statements lines ~under ~field ~printed (Roc line 273) *)
and lines_with_statements (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 273) *)
under; field = field; printed = statements; _ } : Ast.statement Rlist.t at) : Ast.statement Rlist.t at) : lines =
begin
let lines = (lines) in
let lines = Rlist.fold_left (fun lines statement ->
begin
let lines = (lines_with_statement (lines) (({ under = under; field = field; printed = statement } : _ at))) in
lines
end) lines (statements) in
lines
end

(* port-suspect 4 long-function: 581 lines (Roc line 1446) *)

(* port-suspect 2 record-as-named-arguments: 8 callers, every one a literal; reads every field; suggested: lines_with_statement lines ~under ~field ~printed (Roc line 1446) *)
and lines_with_statement (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 1446) *)
under; field = field; printed = statement; _ } : Ast.statement at) : Ast.statement at) : lines =
(match statement with
| Ast.Expression (expression) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "Expression" } : _ at))) in
(lines_with_expression (opened) (({ under = (opened).count; field = "1"; printed = expression } : _ at)))
end)
| Ast.Declare (binding, declarators) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Declare" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_attribute (lines) (({ under = id; field = "1"; printed = (Rlist.of_list [ (binding_text (binding)) ]) } : _ at))) in
let lines = Rlist.fold_left (fun lines declarator ->
begin
let lines = (lines_with_declarator (lines) (({ under = id; field = "2"; printed = declarator } : _ at))) in
lines
end) lines (declarators) in
lines
end)
| Ast.Function_declaration (boxed, slot) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "FunctionDeclaration" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_function (lines) (({ under = id; field = "1"; printed = boxed } : _ at))) in
(lines_with_attribute (lines) (({ under = id; field = "2"; printed = (slot_parts (slot)) } : _ at)))
end)
| Ast.If (test, consequent, alternate) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "If" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_expression (lines) (({ under = id; field = "1"; printed = test } : _ at))) in
let lines = (lines_with_statement (lines) (({ under = id; field = "2"; printed = consequent } : _ at))) in
(lines_with_statement (lines) (({ under = id; field = "3"; printed = alternate } : _ at)))
end)
| Ast.While { while_test = test; while_body = body; while_order = order; while_labels = labels; _ } -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "While" } : _ at)))) in
let lines = (lines_with_node (lines) (({ under = (lines).count; field = "1"; printed = "WhileLoop" } : _ at))) in
let id = (lines).count in
let lines = (lines_with_expression (lines) (({ under = id; field = "test"; printed = test } : _ at))) in
let lines = (lines_with_statement (lines) (({ under = id; field = "body"; printed = body } : _ at))) in
let order_text = (match order with
| Test_first -> ("TestFirst")
| Test_after -> ("TestAfter")) in
let lines = (lines_with_attribute (lines) (({ under = id; field = "order"; printed = (Rlist.of_list [ order_text ]) } : _ at))) in
(lines_with_numbers (lines) (({ under = id; field = "labels"; printed = labels } : _ at)))
end)
| Ast.For { for_labels = labels; for_names = names; for_init = init; for_test = test; for_update = update; for_body = body; for_capture = capture; _ } -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "For" } : _ at)))) in
let lines = (lines_with_node (lines) (({ under = (lines).count; field = "1"; printed = "ForLoop" } : _ at))) in
let id = (lines).count in
let lines = (lines_with_numbers (lines) (({ under = id; field = "labels"; printed = labels } : _ at))) in
let lines = (lines_with_texts (lines) (({ under = id; field = "names"; printed = names } : _ at))) in
let lines = (lines_with_statement (lines) (({ under = id; field = "init"; printed = init } : _ at))) in
let lines = (match test with
| Ast.Tested (expression) -> (begin
let opened = (lines_with_node (lines) (({ under = id; field = "test"; printed = "Tested" } : _ at))) in
(lines_with_expression (opened) (({ under = (opened).count; field = "1"; printed = expression } : _ at)))
end)
| Ast.Always -> ((lines_with_node (lines) (({ under = id; field = "test"; printed = "Always" } : _ at))))) in
let lines = (match update with
| Ast.Updated (expression) -> (begin
let opened = (lines_with_node (lines) (({ under = id; field = "update"; printed = "Updated" } : _ at))) in
(lines_with_expression (opened) (({ under = (opened).count; field = "1"; printed = expression } : _ at)))
end)
| Ast.No_update -> ((lines_with_node (lines) (({ under = id; field = "update"; printed = "NoUpdate" } : _ at))))) in
let lines = (lines_with_statement (lines) (({ under = id; field = "body"; printed = body } : _ at))) in
(lines_with_attribute (lines) (({ under = id; field = "capture"; printed = (Rlist.of_list [ (capture_text (capture)) ]) } : _ at)))
end)
| Ast.For_of { for_of_labels = labels; for_of_binding = binding; for_of_pattern = pattern; for_of_names = names; for_of_iterable = iterable; for_of_body = body; for_of_capture = capture; for_of_position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1704) *)
at; _ } -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "ForOf" } : _ at)))) in
let lines = (lines_with_node (lines) (({ under = (lines).count; field = "1"; printed = "ForOfLoop" } : _ at))) in
let id = (lines).count in
let lines = (lines_with_numbers (lines) (({ under = id; field = "labels"; printed = labels } : _ at))) in
let lines = (lines_with_attribute (lines) (({ under = id; field = "binding"; printed = (Rlist.of_list [ (binding_text (binding)) ]) } : _ at))) in
let lines = (lines_with_pattern (lines) (({ under = id; field = "pattern"; printed = pattern } : _ at))) in
let lines = (lines_with_texts (lines) (({ under = id; field = "names"; printed = names } : _ at))) in
let lines = (lines_with_expression (lines) (({ under = id; field = "iterable"; printed = iterable } : _ at))) in
let lines = (lines_with_statement (lines) (({ under = id; field = "body"; printed = body } : _ at))) in
let lines = (lines_with_attribute (lines) (({ under = id; field = "capture"; printed = (Rlist.of_list [ (capture_text (capture)) ]) } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "at"; printed = at } : _ at)))
end)
| Ast.Block_statement (inner) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "BlockStatement" } : _ at))) in
(lines_with_block (opened) (({ under = (opened).count; field = "1"; printed = inner } : _ at)))
end)
| Ast.Return (expression) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "Return" } : _ at))) in
(lines_with_expression (opened) (({ under = (opened).count; field = "1"; printed = expression } : _ at)))
end)
| Ast.Throw (expression, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1804) *)
at) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Throw" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_expression (lines) (({ under = id; field = "1"; printed = expression } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "2"; printed = at } : _ at)))
end)
| Ast.Try { block = block; handler = handler; finalizer = finalizer; _ } -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Try" } : _ at)))) in
let lines = (lines_with_node (lines) (({ under = (lines).count; field = "1"; printed = "TryStatement" } : _ at))) in
let id = (lines).count in
let lines = (lines_with_block (lines) (({ under = id; field = "block"; printed = block } : _ at))) in
let lines = (match handler with
| Caught (clause) -> (begin
let opened = (lines_with_node (lines) (({ under = id; field = "handler"; printed = "Caught" } : _ at))) in
(lines_with_catch_clause (opened) (({ under = (opened).count; field = "1"; printed = clause } : _ at)))
end)
| Uncaught -> ((lines_with_node (lines) (({ under = id; field = "handler"; printed = "Uncaught" } : _ at))))) in
(match finalizer with
| Finally (finally_block) -> (begin
let opened = (lines_with_node (lines) (({ under = id; field = "finalizer"; printed = "Finally" } : _ at))) in
(lines_with_block (opened) (({ under = (opened).count; field = "1"; printed = finally_block } : _ at)))
end)
| No_finally -> ((lines_with_node (lines) (({ under = id; field = "finalizer"; printed = "NoFinally" } : _ at)))))
end)
| Ast.Switch { switch_discriminant = discriminant; switch_cases = cases; switch_scoping = scoping; switch_capture = capture; _ } -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Switch" } : _ at)))) in
let lines = (lines_with_node (lines) (({ under = (lines).count; field = "1"; printed = "SwitchStatement" } : _ at))) in
let id = (lines).count in
let lines = (lines_with_expression (lines) (({ under = id; field = "discriminant"; printed = discriminant } : _ at))) in
let lines = Rlist.fold_left (fun lines ({ case_test = test; case_statements = statements; _ } : Ast.case) ->
begin
let lines = (lines_with_node (lines) (({ under = id; field = "cases"; printed = "Case" } : _ at))) in
let case_id = (lines).count in
let lines = (match test with
| Matches (expression) -> (begin
let opened = (lines_with_node (lines) (({ under = case_id; field = "test"; printed = "Matches" } : _ at))) in
(lines_with_expression (opened) (({ under = (opened).count; field = "1"; printed = expression } : _ at)))
end)
| Otherwise -> ((lines_with_node (lines) (({ under = case_id; field = "test"; printed = "Otherwise" } : _ at))))) in
let lines = (lines_with_statements (lines) (({ under = case_id; field = "statements"; printed = statements } : _ at))) in
lines
end) lines (cases) in
let lines = (lines_with_scoping (lines) (({ under = id; field = "scoping"; printed = scoping } : _ at))) in
(lines_with_attribute (lines) (({ under = id; field = "capture"; printed = (Rlist.of_list [ (capture_text (capture)) ]) } : _ at)))
end)
| Ast.Break (label) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "Break" } : _ at))) in
(lines_with_attribute (opened) (({ under = (opened).count; field = "1"; printed = (label_parts (label)) } : _ at)))
end)
| Ast.Continue (label) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "Continue" } : _ at))) in
(lines_with_attribute (opened) (({ under = (opened).count; field = "1"; printed = (label_parts (label)) } : _ at)))
end)
| Ast.Labelled (number, inner) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Labelled" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_attribute (lines) (({ under = id; field = "1"; printed = (Rlist.of_list [ (U64.to_str (number)) ]) } : _ at))) in
(lines_with_statement (lines) (({ under = id; field = "2"; printed = inner } : _ at)))
end)
| Ast.Empty -> ((lines_with_node (lines) (({ under = under; field = field; printed = "Empty" } : _ at)))))

(* port-suspect 4 long-function: 71 lines (Roc line 2029) *)

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; tag candidates: field only "1"; suggested: lines_with_catch_clause lines ~under ~field ~parameter ~names ~body ~capture ~at (Roc line 2031) *)
and lines_with_catch_clause (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 2032) *)
under; field = field; printed = ({ catch_parameter = parameter; catch_names = names; catch_body = body; catch_capture = capture; catch_position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 2034) *)
at; _ } : Ast.catch_clause); _ } : Ast.catch_clause at) : Ast.catch_clause at) : lines =
begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "CatchClause" } : _ at)))) in
let id = (lines).count in
let lines = (match parameter with
| Bound (bound) -> (begin
let opened = (lines_with_node (lines) (({ under = id; field = "parameter"; printed = "Bound" } : _ at))) in
(lines_with_pattern (opened) (({ under = (opened).count; field = "1"; printed = bound } : _ at)))
end)
| Unbound -> ((lines_with_node (lines) (({ under = id; field = "parameter"; printed = "Unbound" } : _ at))))) in
let lines = (lines_with_texts (lines) (({ under = id; field = "names"; printed = names } : _ at))) in
let lines = (lines_with_block (lines) (({ under = id; field = "body"; printed = body } : _ at))) in
let lines = (lines_with_attribute (lines) (({ under = id; field = "capture"; printed = (Rlist.of_list [ (capture_text (capture)) ]) } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "at"; printed = at } : _ at)))
end

(* port-suspect 4 long-function: 111 lines (Roc line 608) *)

(* port-suspect 2 record-as-named-arguments: 8 callers, every one a literal; reads every field; tag candidates: field only "1", "pattern"; suggested: lines_with_pattern lines ~under ~field ~printed (Roc line 608) *)
and lines_with_pattern (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 608) *)
under; field = field; printed = pattern; _ } : Ast.pattern at) : Ast.pattern at) : lines =
(match pattern with
| Ast.Leaf (target) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "Leaf" } : _ at))) in
(lines_with_target (opened) (({ under = (opened).count; field = "1"; printed = target } : _ at)))
end)
| Ast.Array_pattern (items, rest) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "ArrayPattern" } : _ at)))) in
let id = (lines).count in
let lines = Rlist.fold_left (fun lines item ->
begin
let lines = (match item with
| Ast.Hole -> ((lines_with_node (lines) (({ under = id; field = "1"; printed = "Hole" } : _ at))))
| Ast.Item (inner, default) -> (begin
let item = ((lines_with_node (lines) (({ under = id; field = "1"; printed = "Item" } : _ at)))) in
let item_id = (item).count in
let item = (lines_with_pattern (item) (({ under = item_id; field = "1"; printed = inner } : _ at))) in
(lines_with_default (item) (({ under = item_id; field = "2"; printed = default } : _ at)))
end)) in
lines
end) lines (items) in
(lines_with_rest (lines) (({ under = id; field = "2"; printed = rest } : _ at)))
end)
| Ast.Object_pattern (properties, rest) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "ObjectPattern" } : _ at)))) in
let id = (lines).count in
let lines = Rlist.fold_left (fun lines ({ property_pattern_key = key; property_pattern_pattern = inner; property_pattern_default = default; _ } : Ast.property_pattern) ->
begin
let lines = (lines_with_node (lines) (({ under = id; field = "1"; printed = "PropertyPattern" } : _ at))) in
let property_id = (lines).count in
let lines = (lines_with_text (lines) (({ under = property_id; field = "key"; printed = key } : _ at))) in
let lines = (lines_with_pattern (lines) (({ under = property_id; field = "pattern"; printed = inner } : _ at))) in
let lines = (lines_with_default (lines) (({ under = property_id; field = "default"; printed = default } : _ at))) in
lines
end) lines (properties) in
(lines_with_rest (lines) (({ under = id; field = "2"; printed = rest } : _ at)))
end))

(* port-suspect 2 record-as-named-arguments: 3 callers, every one a literal; reads every field; tag candidates: field only "2", "default"; suggested: lines_with_default lines ~under ~field ~printed (Roc line 576) *)
and lines_with_default (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 576) *)
under; field = field; printed = default; _ } : Ast.default at) : Ast.default at) : lines =
(match default with
| Ast.Defaulted (expression) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "Defaulted" } : _ at))) in
(lines_with_expression (opened) (({ under = (opened).count; field = "1"; printed = expression } : _ at)))
end)
| Ast.No_default -> ((lines_with_node (lines) (({ under = under; field = field; printed = "NoDefault" } : _ at)))))

(* port-suspect 4 long-function: 483 lines (Roc line 821) *)

(* port-suspect 2 record-as-named-arguments: 37 callers, every one a literal; reads every field; suggested: lines_with_expression lines ~under ~field ~printed (Roc line 821) *)
and lines_with_expression (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 821) *)
under; field = field; printed = expression; _ } : Ast.expression at) : Ast.expression at) : lines =
(match expression with
| Ast.Number (number, spelling) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Number" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_attribute (lines) (({ under = id; field = "1"; printed = (Rlist.of_list [ (Token_lines.f64_bits (number)) ]) } : _ at))) in
(lines_with_attribute (lines) (({ under = id; field = "2"; printed = (Rlist.of_list [ (Token_lines.spelling_text (spelling)) ]) } : _ at)))
end)
| Ast.Text (text) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "Text" } : _ at))) in
(lines_with_text (opened) (({ under = (opened).count; field = "1"; printed = text } : _ at)))
end)
| Ast.Template (pieces, substitutions, places) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Template" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_texts (lines) (({ under = id; field = "1"; printed = pieces } : _ at))) in
let lines = (lines_with_expressions (lines) (({ under = id; field = "2"; printed = substitutions } : _ at))) in
let lines = Rlist.fold_left (fun lines place ->
begin
let lines = (lines_with_place (lines) (({ under = id; field = "3"; printed = place } : _ at))) in
lines
end) lines (places) in
lines
end)
| Ast.Boolean (truth) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "Boolean" } : _ at))) in
let truth_text = (if truth then (begin
"True"
end)
else (begin
"False"
end)) in
(lines_with_attribute (opened) (({ under = (opened).count; field = "1"; printed = (Rlist.of_list [ truth_text ]) } : _ at)))
end)
| Ast.Null -> ((lines_with_node (lines) (({ under = under; field = field; printed = "Null" } : _ at))))
| Ast.Undefined -> ((lines_with_node (lines) (({ under = under; field = field; printed = "Undefined" } : _ at))))
| Ast.Name (name, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 902) *)
at) -> ((lines_with_name (lines) (({ under = under; field = field; printed = ({ kind = "Name"; name = name; slot = slot; position = at } : printed_name) } : _ at))))
| Ast.Array_lit (items, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 910) *)
at) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "ArrayLit" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_elements (lines) (({ under = id; field = "1"; printed = items } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "2"; printed = at } : _ at)))
end)
| Ast.Object_lit (parts) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "ObjectLit" } : _ at))) in
(lines_with_object_parts (opened) (({ under = (opened).count; field = "1"; printed = parts } : _ at)))
end)
| Ast.Unary (operator, operand, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 941) *)
at) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Unary" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_attribute (lines) (({ under = id; field = "1"; printed = (Rlist.of_list [ (unary_text (operator)) ]) } : _ at))) in
let lines = (lines_with_expression (lines) (({ under = id; field = "2"; printed = operand } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "3"; printed = at } : _ at)))
end)
| Ast.Binary (operator, left, right, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 969) *)
at) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Binary" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_attribute (lines) (({ under = id; field = "1"; printed = (Rlist.of_list [ (binary_text (operator)) ]) } : _ at))) in
let lines = (lines_with_expression (lines) (({ under = id; field = "2"; printed = left } : _ at))) in
let lines = (lines_with_expression (lines) (({ under = id; field = "3"; printed = right } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "4"; printed = at } : _ at)))
end)
| Ast.Logical (operator, left, right) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Logical" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_attribute (lines) (({ under = id; field = "1"; printed = (Rlist.of_list [ (logical_text (operator)) ]) } : _ at))) in
let lines = (lines_with_expression (lines) (({ under = id; field = "2"; printed = left } : _ at))) in
(lines_with_expression (lines) (({ under = id; field = "3"; printed = right } : _ at)))
end)
| Ast.Conditional (test, consequent, alternate) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Conditional" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_expression (lines) (({ under = id; field = "1"; printed = test } : _ at))) in
let lines = (lines_with_expression (lines) (({ under = id; field = "2"; printed = consequent } : _ at))) in
(lines_with_expression (lines) (({ under = id; field = "3"; printed = alternate } : _ at)))
end)
| Ast.Assign (written, operator, assigned, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1061) *)
at) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Assign" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_target (lines) (({ under = id; field = "1"; printed = written } : _ at))) in
let lines = (lines_with_attribute (lines) (({ under = id; field = "2"; printed = (assignment_parts (operator)) } : _ at))) in
let lines = (lines_with_expression (lines) (({ under = id; field = "3"; printed = assigned } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "4"; printed = at } : _ at)))
end)
| Ast.Update (written, step, fixity, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1097) *)
at) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Update" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_target (lines) (({ under = id; field = "1"; printed = written } : _ at))) in
let step_text = (match step with
| Ast.Increment -> ("Increment")
| Ast.Decrement -> ("Decrement")) in
let lines = (lines_with_attribute (lines) (({ under = id; field = "2"; printed = (Rlist.of_list [ step_text ]) } : _ at))) in
let fixity_text = (match fixity with
| Ast.Prefix -> ("Prefix")
| Ast.Postfix -> ("Postfix")) in
let lines = (lines_with_attribute (lines) (({ under = id; field = "3"; printed = (Rlist.of_list [ fixity_text ]) } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "4"; printed = at } : _ at)))
end)
| Ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1141) *)
object_, name, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1141) *)
at) -> ((lines_with_member (lines) (({ under = under; field = field; printed = ({ kind = "Member"; object_ = object_; name = name; position = at } : printed_member) } : _ at))))
| Ast.Index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1149) *)
object_, index, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1149) *)
at) -> ((lines_with_index (lines) (({ under = under; field = field; printed = ({ kind = "Index"; object_ = object_; index = index; position = at } : printed_index) } : _ at))))
| Ast.Call (callee, arguments, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1157) *)
at) -> ((lines_with_call (lines) (({ under = under; field = field; printed = ({ kind = "Call"; callee = callee; arguments = arguments; position = at } : printed_call) } : _ at))))
| Ast.Optional_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1165) *)
object_, name, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1165) *)
at) -> ((lines_with_member (lines) (({ under = under; field = field; printed = ({ kind = "OptionalMember"; object_ = object_; name = name; position = at } : printed_member) } : _ at))))
| Ast.Optional_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1173) *)
object_, index, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1173) *)
at) -> ((lines_with_index (lines) (({ under = under; field = field; printed = ({ kind = "OptionalIndex"; object_ = object_; index = index; position = at } : printed_index) } : _ at))))
| Ast.Optional_call (callee, arguments, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1181) *)
at) -> ((lines_with_call (lines) (({ under = under; field = field; printed = ({ kind = "OptionalCall"; callee = callee; arguments = arguments; position = at } : printed_call) } : _ at))))
| Ast.Chain (inner) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "Chain" } : _ at))) in
(lines_with_expression (opened) (({ under = (opened).count; field = "1"; printed = inner } : _ at)))
end)
| Ast.Function (boxed) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "Function" } : _ at))) in
(lines_with_function (opened) (({ under = (opened).count; field = "1"; printed = boxed } : _ at)))
end)
| Ast.Destructure (written, assigned, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1211) *)
at) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Destructure" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_pattern (lines) (({ under = id; field = "1"; printed = written } : _ at))) in
let lines = (lines_with_expression (lines) (({ under = id; field = "2"; printed = assigned } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "3"; printed = at } : _ at)))
end)
| Ast.New (callee, arguments, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1239) *)
at) -> ((lines_with_call (lines) (({ under = under; field = field; printed = ({ kind = "New"; callee = callee; arguments = arguments; position = at } : printed_call) } : _ at))))
| Ast.Instance (classes, methods) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Instance" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_texts (lines) (({ under = id; field = "1"; printed = classes } : _ at))) in
(lines_with_expression (lines) (({ under = id; field = "2"; printed = methods } : _ at)))
end)
| Ast.Instance_of (tested, 
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 1267) *)
class_, name, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1267) *)
at) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "InstanceOf" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_expression (lines) (({ under = id; field = "1"; printed = tested } : _ at))) in
let lines = (lines_with_expression (lines) (({ under = id; field = "2"; printed = class_ } : _ at))) in
let lines = (lines_with_text (lines) (({ under = id; field = "3"; printed = name } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "4"; printed = at } : _ at)))
end))

(* port-suspect 2 record-as-named-arguments: 3 callers, every one a literal; reads every field; suggested: lines_with_call lines ~under ~field ~kind ~callee ~arguments ~at (Roc line 1409) *)
and lines_with_call (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 1410) *)
under; field = field; printed = ({ kind = kind; callee = callee; arguments = arguments; position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1412) *)
at; _ } : printed_call); _ } : printed_call at) : printed_call at) : lines =
begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = kind } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_expression (lines) (({ under = id; field = "1"; printed = callee } : _ at))) in
let lines = (lines_with_elements (lines) (({ under = id; field = "2"; printed = arguments } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "3"; printed = at } : _ at)))
end

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; tag candidates: field only "1", "2"; suggested: lines_with_elements lines ~under ~field ~printed (Roc line 291) *)
and lines_with_elements (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 291) *)
under; field = field; printed = elements; _ } : Ast.element Rlist.t at) : Ast.element Rlist.t at) : lines =
begin
let lines = (lines) in
let lines = Rlist.fold_left (fun lines element ->
begin
let lines = (match element with
| Ast.Single (expression) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "Single" } : _ at))) in
(lines_with_expression (opened) (({ under = (opened).count; field = "1"; printed = expression } : _ at)))
end)
| Ast.Spread (expression, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 306) *)
at) -> ((lines_with_spread (lines) (({ under = under; field = field; printed = ({ expression = expression; position = at } : printed_spread) } : _ at))))) in
lines
end) lines (elements) in
lines
end

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; suggested: lines_with_spread lines ~under ~field ~expression ~at (Roc line 320) *)
and lines_with_spread (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 320) *)
under; field = field; printed = ({ expression = expression; position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 320) *)
at; _ } : printed_spread); _ } : printed_spread at) : printed_spread at) : lines =
begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Spread" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_expression (lines) (({ under = id; field = "1"; printed = expression } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "2"; printed = at } : _ at)))
end

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; tag candidates: field only "2"; suggested: lines_with_expressions lines ~under ~field ~printed (Roc line 282) *)
and lines_with_expressions (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 282) *)
under; field = field; printed = expressions; _ } : Ast.expression Rlist.t at) : Ast.expression Rlist.t at) : lines =
begin
let lines = (lines) in
let lines = Rlist.fold_left (fun lines expression ->
begin
let lines = (lines_with_expression (lines) (({ under = under; field = field; printed = expression } : _ at))) in
lines
end) lines (expressions) in
lines
end

(* port-suspect 4 long-function: 89 lines (Roc line 384) *)

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; tag candidates: field only "1"; suggested: lines_with_function lines ~under ~field ~name ~parameters ~binding ~names ~statements ~capture ~form ~at (Roc line 386) *)
and lines_with_function (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 387) *)
under; field = field; printed = ({ function_name = name; function_parameters = parameters; function_binding = binding; function_names = names; function_statements = statements; function_capture = capture; function_form = form; function_position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 397) *)
at; _ } : Ast.function_definition); _ } : Ast.function_definition at) : Ast.function_definition at) : lines =
begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "FunctionDefinition" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_text (lines) (({ under = id; field = "name"; printed = name } : _ at))) in
let lines = (lines_with_texts (lines) (({ under = id; field = "parameters"; printed = parameters } : _ at))) in
let lines = (lines_with_parameter_binding (lines) (({ under = id; field = "binding"; printed = binding } : _ at))) in
let lines = (lines_with_texts (lines) (({ under = id; field = "names"; printed = names } : _ at))) in
let lines = (lines_with_statements (lines) (({ under = id; field = "statements"; printed = statements } : _ at))) in
let lines = (lines_with_attribute (lines) (({ under = id; field = "capture"; printed = (Rlist.of_list [ (capture_text (capture)) ]) } : _ at))) in
let form_text = (match form with
| Ast.Ordinary -> ("Ordinary")
| Ast.Makes_instances -> ("MakesInstances")
| Ast.Method -> ("Method")) in
let lines = (lines_with_attribute (lines) (({ under = id; field = "form"; printed = (Rlist.of_list [ form_text ]) } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "at"; printed = at } : _ at)))
end

(* port-suspect 4 long-function: 42 lines (Roc line 475) *)

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; tag candidates: field only "binding"; suggested: lines_with_parameter_binding lines ~under ~field ~printed (Roc line 475) *)
and lines_with_parameter_binding (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 475) *)
under; field = field; printed = binding; _ } : Ast.parameter_binding at) : Ast.parameter_binding at) : lines =
(match binding with
| Ast.Plain -> ((lines_with_node (lines) (({ under = under; field = field; printed = "Plain" } : _ at))))
| Ast.Patterned { items = items; rest = rest; _ } -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Patterned" } : _ at)))) in
let id = (lines).count in
let lines = Rlist.fold_left (fun lines ({ parameter_pattern = pattern; parameter_default = default; _ } : Ast.parameter) ->
begin
let lines = (lines_with_node (lines) (({ under = id; field = "items"; printed = "Parameter" } : _ at))) in
let item_id = (lines).count in
let lines = (lines_with_pattern (lines) (({ under = item_id; field = "pattern"; printed = pattern } : _ at))) in
let lines = (lines_with_default (lines) (({ under = item_id; field = "default"; printed = default } : _ at))) in
lines
end) lines (items) in
(lines_with_rest (lines) (({ under = id; field = "rest"; printed = rest } : _ at)))
end))

(* port-suspect 2 record-as-named-arguments: 3 callers, every one a literal; reads every field; tag candidates: field only "2", "rest"; suggested: lines_with_rest lines ~under ~field ~printed (Roc line 592) *)
and lines_with_rest (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 592) *)
under; field = field; printed = rest; _ } : Ast.rest at) : Ast.rest at) : lines =
(match rest with
| Ast.Rest_of (inner) -> (begin
let opened = (lines_with_node (lines) (({ under = under; field = field; printed = "RestOf" } : _ at))) in
(lines_with_pattern (opened) (({ under = (opened).count; field = "1"; printed = inner } : _ at)))
end)
| Ast.No_rest -> ((lines_with_node (lines) (({ under = under; field = field; printed = "NoRest" } : _ at)))))

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; suggested: lines_with_index lines ~under ~field ~kind ~object ~index ~at (Roc line 1363) *)
and lines_with_index (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 1364) *)
under; field = field; printed = ({ kind = kind; object_ = 
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1366) *)
object_; index = index; position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1366) *)
at; _ } : printed_index); _ } : printed_index at) : printed_index at) : lines =
begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = kind } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_expression (lines) (({ under = id; field = "1"; printed = object_ } : _ at))) in
let lines = (lines_with_expression (lines) (({ under = id; field = "2"; printed = index } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "3"; printed = at } : _ at)))
end

(* port-suspect 2 record-as-named-arguments: 2 callers, every one a literal; reads every field; suggested: lines_with_member lines ~under ~field ~kind ~object ~name ~at (Roc line 1317) *)
and lines_with_member (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 1318) *)
under; field = field; printed = ({ kind = kind; object_ = 
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1320) *)
object_; name = name; position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1320) *)
at; _ } : printed_member); _ } : printed_member at) : printed_member at) : lines =
begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = kind } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_expression (lines) (({ under = id; field = "1"; printed = object_ } : _ at))) in
let lines = (lines_with_text (lines) (({ under = id; field = "2"; printed = name } : _ at))) in
(lines_with_place (lines) (({ under = id; field = "3"; printed = at } : _ at)))
end

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; tag candidates: field only "1"; suggested: lines_with_object_parts lines ~under ~field ~printed (Roc line 342) *)
and lines_with_object_parts (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 342) *)
under; field = field; printed = parts; _ } : Ast.object_part Rlist.t at) : Ast.object_part Rlist.t at) : lines =
begin
let lines = (lines) in
let lines = Rlist.fold_left (fun lines part ->
begin
let lines = (match part with
| Ast.Field { property_key = key; property_value = value; _ } -> (begin
let field = ((lines_with_node (lines) (({ under = under; field = field; printed = "Field" } : _ at)))) in
let field = (lines_with_node (field) (({ under = (field).count; field = "1"; printed = "Property" } : _ at))) in
let id = (field).count in
let field = (lines_with_text (field) (({ under = id; field = "key"; printed = key } : _ at))) in
(lines_with_expression (field) (({ under = id; field = "value"; printed = value } : _ at)))
end)
| Object_spread (expression, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 374) *)
at) -> ((lines_with_spread (lines) (({ under = under; field = field; printed = ({ expression = expression; position = at } : printed_spread) } : _ at))))) in
lines
end) lines (parts) in
lines
end

(* port-suspect 4 long-function: 50 lines (Roc line 721) *)

(* port-suspect 2 record-as-named-arguments: 3 callers, every one a literal; reads every field; tag candidates: field only "1"; suggested: lines_with_target lines ~under ~field ~printed (Roc line 721) *)
and lines_with_target (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 721) *)
under; field = field; printed = target; _ } : Ast.target at) : Ast.target at) : lines =
(match target with
| Ast.To_name (name, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 722) *)
at) -> ((lines_with_name (lines) (({ under = under; field = field; printed = ({ kind = "ToName"; name = name; slot = slot; position = at } : printed_name) } : _ at))))
| Ast.To_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 730) *)
object_, name) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "ToMember" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_expression (lines) (({ under = id; field = "1"; printed = object_ } : _ at))) in
(lines_with_text (lines) (({ under = id; field = "2"; printed = name } : _ at)))
end)
| Ast.To_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 750) *)
object_, index) -> (begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "ToIndex" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_expression (lines) (({ under = id; field = "1"; printed = object_ } : _ at))) in
(lines_with_expression (lines) (({ under = id; field = "2"; printed = index } : _ at)))
end))

(* port-suspect 4 long-function: 55 lines (Roc line 519) *)

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; tag candidates: field only "2"; suggested: lines_with_declarator lines ~under ~field ~pattern ~init ~at (Roc line 521) *)
and lines_with_declarator (lines : lines) (({ under = 
(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 522) *)
under; field = field; printed = ({ declarator_pattern = pattern; declarator_init = init; declarator_position = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 524) *)
at; _ } : Ast.declarator); _ } : Ast.declarator at) : Ast.declarator at) : lines =
begin
let lines = ((lines_with_node (lines) (({ under = under; field = field; printed = "Declarator" } : _ at)))) in
let id = (lines).count in
let lines = (lines_with_pattern (lines) (({ under = id; field = "pattern"; printed = pattern } : _ at))) in
let lines = (match init with
| Ast.Initialized (expression) -> (begin
let opened = (lines_with_node (lines) (({ under = id; field = "init"; printed = "Initialized" } : _ at))) in
(lines_with_expression (opened) (({ under = (opened).count; field = "1"; printed = expression } : _ at)))
end)
| Ast.Uninitialized -> ((lines_with_node (lines) (({ under = id; field = "init"; printed = "Uninitialized" } : _ at))))) in
(lines_with_place (lines) (({ under = id; field = "at"; printed = at } : _ at)))
end

let lines_of (parsed : (Ast.program, Lexer.fault) result) : Rstr.t =
(match parsed with
| Ok (program) -> (begin
let start = ({ out = ((header) ^ "\n"); count = 0 } : lines) in
((lines_with_block (start) (({ under = 0; field = "program"; printed = program } : _ at)))).out
end)
| Error (fault) -> ((Rstr.concat (((header) ^ "\n")) ((Token_lines.fault_line (fault))))))
