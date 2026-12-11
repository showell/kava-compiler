(* Generated from kava/roc/KavaOwnershipWalk.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type block_argument = 
(* port-suspect 2 anonymous-record-type: named for the record block takes as argument (Roc line 16) *)
{ code : Roc_shaped_ast.block; flow : Kava_ownership_types.flow }

type function_made_argument = 
(* port-suspect 2 anonymous-record-type: named for the record function_made takes as argument (Roc line 530) *)
{ code : Roc_shaped_ast.function_definition; flow : Kava_ownership_types.flow; lent_items : Kava_ownership_types.items }

type expressions_argument = 
(* port-suspect 2 anonymous-record-type: named for the record expressions takes as argument (Roc line 625) *)
{ codes : Roc_shaped_ast.expression Rlist.t; handling : Kava_ownership_types.handling; flow : Kava_ownership_types.flow }

type operands_argument = 
(* port-suspect 2 anonymous-record-type: named for the record operands takes as argument (Roc line 639) *)
{ code : (Roc_shaped_ast.expression * Roc_shaped_ast.expression); handlings : (Kava_ownership_types.handling * Kava_ownership_types.handling); flow : Kava_ownership_types.flow }

type expression_argument = 
(* port-suspect 2 anonymous-record-type: named for the record expression takes as argument (Roc line 678) *)
{ code : Roc_shaped_ast.expression; handling : Kava_ownership_types.handling; flow : Kava_ownership_types.flow }

type owned_append_argument = 
(* port-suspect 2 anonymous-record-type: named for the record owned_append takes as argument (Roc line 916) *)
{ name : Kava_ownership_names.name_assigned_argument; appended_at : Lexer.source_position; piece : Roc_shaped_ast.expression; append : Kava_ownership_types.append }

type expression_walked_at_given_operator_target = 
(* port-suspect 2 anonymous-record-type: named for the record expression_walked builds (Roc line 806) *)
{ 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 806) *)
at : Lexer.source_position; given : Roc_shaped_ast.expression; operator : Roc_shaped_ast.assignment_operator; target : Roc_shaped_ast.target }

type expression_walked_arguments_at_callee = 
(* port-suspect 2 anonymous-record-type: named for the record expression_walked builds (Roc line 851) *)
{ arguments : Roc_shaped_ast.element Rlist.t; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 851) *)
at : Lexer.source_position; callee : Roc_shaped_ast.expression }

exception Fault of Lexer.fault

(* A result's value, or its Err raised as Fault. *)
let or_fault = function Ok value -> value | Error error -> raise (Fault error)

let rec block ~code:(code) ~flow:(flow) : (Kava_ownership_types.out, Lexer.fault) result =
(match ((match (code : Roc_shaped_ast.block).block_scope with
| Roc_shaped_ast.Scoped (_) -> (begin
let entered = (Kava_ownership_scopes.scope_entered (flow)) in
let out = (statements ~codes:((code : Roc_shaped_ast.block).block_statements) ~flow:((entered : Kava_ownership_scopes.scope_entered_result).flow)) in
(Kava_ownership_paths.prune_out (out) ((entered : Kava_ownership_scopes.scope_entered_result).serial))
end)
| Roc_shaped_ast.Unscoped -> ((statements ~codes:((code : Roc_shaped_ast.block).block_statements) ~flow:(flow))))) with value -> Ok value | exception Fault error -> Error error)

and statements ~codes:(codes) ~flow:(flow) : Kava_ownership_types.out =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 36) *)
let exception Early_return of Kava_ownership_types.out in
try
begin
let outer_walk = (flow : Kava_ownership_types.flow).walk in
let flow' = ref ((or_fault ((Kava_ownership_scopes.hoisted_flow ~codes:(codes) ~flow:(flow))))) in
let jumps = ref (Rlist.empty) in
Rlist.iter (codes) (fun each ->
begin
let out = (or_fault ((statement ~code:(each) ~flow:(!flow')))) in
jumps := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 45) *)
(Rlist.concat (!jumps) ((out : Kava_ownership_types.out).jumps));
(match (Kava_ownership_paths.next_flow (out) (outer_walk)) with
| Kava_ownership_paths.Reached (next) -> (begin
flow' := next;
()
end)
| Kava_ownership_paths.Unreached -> (begin
raise (Early_return (({ falls = None; jumps = !jumps; gathered = (out : Kava_ownership_types.out).gathered } : Kava_ownership_types.out)))
end))
end);
({ falls = Some ((!flow' : Kava_ownership_types.flow).path); jumps = !jumps; gathered = (!flow' : Kava_ownership_types.flow).gathered } : Kava_ownership_types.out)
end
with Early_return value -> value

(* port-suspect 4 long-function: 98 lines (Roc line 70) *)
and statement ~code:(code) ~flow:(flow) : (Kava_ownership_types.out, Lexer.fault) result =
(match ((match code with
| Roc_shaped_ast.Expression (tree) -> (begin
let read = (or_fault ((expression ~code:(tree) ~handling:(Kava_ownership_types.Lent) ~flow:(flow)))) in
(Kava_ownership_paths.falling (read))
end)
| Roc_shaped_ast.Declare (_, declarators) -> (begin
let flow' = ref (flow) in
Rlist.iter (declarators) (fun declarator ->
begin
flow' := (match (declarator : Roc_shaped_ast.declarator).declarator_init with
| Roc_shaped_ast.Initialized (tree) -> ((or_fault ((expression ~code:(tree) ~handling:(Kava_ownership_types.Moved) ~flow:(!flow')))))
| Roc_shaped_ast.Uninitialized -> (!flow'));
flow' := (or_fault ((pattern_declared ~code:((declarator : Roc_shaped_ast.declarator).declarator_pattern) ~flow:(!flow'))));
()
end);
(Kava_ownership_paths.falling (!flow'))
end)
| Roc_shaped_ast.Function_declaration (definition, _) -> (begin
let made = (function_made ~code:(definition) ~flow:(flow) ~lent_items:(Kava_ownership_types.No_items)) in
(Kava_ownership_paths.falling (made))
end)
| Roc_shaped_ast.If (test, yes, no) -> (begin
let tested = (or_fault ((expression ~code:(test) ~handling:(Kava_ownership_types.Test) ~flow:(flow)))) in
let yes_out = (or_fault ((statement ~code:(yes) ~flow:(tested)))) in
let no_flow = ({ (tested) with gathered = (yes_out : Kava_ownership_types.out).gathered } : Kava_ownership_types.flow) in
let no_out = (or_fault ((statement ~code:(no) ~flow:(no_flow)))) in
let paths = (Rlist.concat ((Kava_ownership_paths.falls_paths (yes_out))) ((Kava_ownership_paths.falls_paths (no_out)))) in
({ falls = (Kava_ownership_paths.join_falls (paths)); jumps = (Rlist.concat ((yes_out : Kava_ownership_types.out).jumps) ((no_out : Kava_ownership_types.out).jumps)); gathered = (no_out : Kava_ownership_types.out).gathered } : Kava_ownership_types.out)
end)
| Roc_shaped_ast.While (loop) -> ((while_statement ~code:(loop) ~flow:(flow)))
| Roc_shaped_ast.For (loop) -> ((stepped_loop_out ~code:(loop) ~flow:(flow)))
| Roc_shaped_ast.For_of (loop) -> ((item_loop_out ~code:(loop) ~flow:(flow)))
| Roc_shaped_ast.Block_statement (tree_block) -> ((or_fault ((block ~code:(tree_block) ~flow:(flow)))))
| Roc_shaped_ast.Return (tree) -> (begin
let given = (or_fault ((expression ~code:(tree) ~handling:(Kava_ownership_types.Moved) ~flow:(flow)))) in
({ falls = None; jumps = Rlist.empty; gathered = (given : Kava_ownership_types.flow).gathered } : Kava_ownership_types.out)
end)
| Roc_shaped_ast.Throw (tree, _) -> (begin
let given = (or_fault ((expression ~code:(tree) ~handling:(Kava_ownership_types.Moved) ~flow:(flow)))) in
({ falls = None; jumps = Rlist.empty; gathered = (given : Kava_ownership_types.flow).gathered } : Kava_ownership_types.out)
end)
| Roc_shaped_ast.Try (tried) -> ((try_statement ~code:(tried) ~flow:(flow)))
| Roc_shaped_ast.Switch (switch) -> ((switch_statement ~code:(switch) ~flow:(flow)))
| Roc_shaped_ast.Break (label) -> (begin
let jump = ({ kind = Kava_ownership_types.Breaks; label = label; path = (flow : Kava_ownership_types.flow).path } : Kava_ownership_types.jump) in
({ falls = None; jumps = (Rlist.of_list [ jump ]); gathered = (flow : Kava_ownership_types.flow).gathered } : Kava_ownership_types.out)
end)
| Roc_shaped_ast.Continue (label) -> (begin
let jump = ({ kind = Kava_ownership_types.Continues; label = label; path = (flow : Kava_ownership_types.flow).path } : Kava_ownership_types.jump) in
({ falls = None; jumps = (Rlist.of_list [ jump ]); gathered = (flow : Kava_ownership_types.flow).gathered } : Kava_ownership_types.out)
end)
| Roc_shaped_ast.Labelled (label, body) -> (begin
let out = (or_fault ((statement ~code:(body) ~flow:(flow)))) in
let is_mine = (fun jump ->
(((((jump : Kava_ownership_types.jump).kind) = (Kava_ownership_types.Breaks))) && ((((jump : Kava_ownership_types.jump).label) = (Roc_shaped_ast.Named (label)))))) in
let mine = (Rlist.map ((Rlist.keep_if ((out : Kava_ownership_types.out).jumps) (is_mine))) ((fun jump ->
(jump : Kava_ownership_types.jump).path))) in
(let evaluated_1 = (Kava_ownership_paths.join_falls ((Rlist.concat ((Kava_ownership_paths.falls_paths (out))) (mine)))) in
let evaluated_2 = (Rlist.drop_if ((out : Kava_ownership_types.out).jumps) (is_mine)) in
({ falls = evaluated_1; jumps = evaluated_2; gathered = (out : Kava_ownership_types.out).gathered } : Kava_ownership_types.out))
end)
| Roc_shaped_ast.Empty -> ((Kava_ownership_paths.falling (flow))))) with value -> Ok value | exception Fault error -> Error error)

and expression ~code:(code) ~handling:(handling) ~flow:(flow) : (Kava_ownership_types.flow, Lexer.fault) result =
(match (begin
let keeps = ((((handling) = (Kava_ownership_types.Kept))) || (((((handling) = (Kava_ownership_types.Moved))) || (((handling) = (Kava_ownership_types.Handed)))))) in
(if keeps then (begin
(match (Kava_ownership_holds.part_of (code) (flow)) with
| Some (part) -> (begin

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 688) *)
let at = (Kava_ownership_holds.reach_start (code)) in
let why = (Kava_ownership_holds.part_kept (((part : Kava_ownership_holds.part_of_result).reached : Kava_ownership_types.reached).root) ((part : Kava_ownership_holds.part_of_result).reach)) in
(raise (Fault ((Kava_ownership_names.fault_at (at) (why)))))
end)
| None -> (()))
end));
(expression_walked ~code:(code) ~handling:(handling) ~flow:(flow))
end) with value -> Ok value | exception Fault error -> Error error)

(* port-suspect 4 long-function: 193 lines (Roc line 703) *)
and expression_walked ~code:(code) ~handling:(handling) ~flow:(flow) : Kava_ownership_types.flow =
(match code with
| Roc_shaped_ast.Name (name, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 704) *)
at) -> (begin
let is_handed = ((((handling) = (Kava_ownership_types.Moved))) && ((((Kava_ownership_names.argument_hold ((flow : Kava_ownership_types.flow).walk) (at))) = (Kava_checks.Owned)))) in
let given = (if is_handed then (begin
Kava_ownership_types.Handed
end)
else (begin
handling
end)) in
(or_fault ((Kava_ownership_names.name_used (({ name = name; slot = slot; at = at; handling = given } : Kava_ownership_names.name_used_argument)) (flow))))
end)
| Roc_shaped_ast.Template (texts, parts, _) -> (begin
let part_handling = (if (Rlist.any (texts) ((fun text ->
(not ((Rstr.is_empty (text))))))) then (begin
Kava_ownership_types.Lent
end)
else (begin
Kava_ownership_types.Kept
end)) in
(expressions ~codes:(parts) ~handling:(part_handling) ~flow:(flow))
end)
| Roc_shaped_ast.Array_lit (items, _) -> ((elements ~codes:(items) ~handling:(Kava_ownership_types.Moved) ~flow:(flow)))
| Roc_shaped_ast.Object_lit (parts) -> (begin
let flow' = ref (flow) in
Rlist.iter (parts) (fun part ->
begin
(match part with
| Roc_shaped_ast.Field { property_key = "take"; property_value = Roc_shaped_ast.Function (definition); _ } -> (begin
let reserved = "`take` is kava's: it moves an item out of a Map or an Array" in
let why = ((reserved) ^ ", so a method can't be named `take`: name it otherwise") in
(raise (Fault ((Kava_ownership_names.fault_at ((definition : Roc_shaped_ast.function_definition).function_position) (why)))))
end)
| _ -> (()));
flow' := (match part with
| Roc_shaped_ast.Field (property) -> ((or_fault ((expression ~code:((property : Roc_shaped_ast.property).property_value) ~handling:(Kava_ownership_types.Moved) ~flow:(!flow')))))
| Roc_shaped_ast.Object_spread (spread, _) -> ((spread_walked ~code:(spread) ~flow:(!flow'))));
()
end);
!flow'
end)
| Roc_shaped_ast.Unary (_, operand, _) -> ((or_fault ((expression ~code:(operand) ~handling:(Kava_ownership_types.Lent) ~flow:(flow)))))
| Roc_shaped_ast.Binary (Roc_shaped_ast.Add, left, right, _) -> (begin
let is_read = (fun operand ->
(match (Kava_ownership_holds.part_of (operand) (flow)) with
| Some (_) -> (true)
| None -> (false))) in
let left_handling = (if (((Kava_ownership_handlings.is_lengthening (right))) || ((is_read (left)))) then (begin
Kava_ownership_types.Lent
end)
else (begin
Kava_ownership_types.Kept
end)) in
let right_handling = (if (((Kava_ownership_handlings.is_lengthening (left))) || ((is_read (right)))) then (begin
Kava_ownership_types.Lent
end)
else (begin
Kava_ownership_types.Kept
end)) in
(operands ~code:((left, right)) ~handlings:((left_handling, right_handling)) ~flow:(flow))
end)
| Roc_shaped_ast.Binary (_, left, right, _) -> ((operands ~code:((left, right)) ~handlings:((Kava_ownership_types.Lent, Kava_ownership_types.Lent)) ~flow:(flow)))
| Roc_shaped_ast.Logical (_, left, right) -> (begin
let side = (if ((handling) = (Kava_ownership_types.Test)) then (begin
Kava_ownership_types.Test
end)
else (begin
Kava_ownership_types.Kept
end)) in
let read = (or_fault ((expression ~code:(left) ~handling:(side) ~flow:(flow)))) in
let taken = (or_fault ((expression ~code:(right) ~handling:(side) ~flow:(read)))) in
(Kava_ownership_paths.either (read) (taken))
end)
| Roc_shaped_ast.Conditional (test, yes, no) -> (begin
let tested = (or_fault ((expression ~code:(test) ~handling:(Kava_ownership_types.Test) ~flow:(flow)))) in
let yes_flow = (or_fault ((expression ~code:(yes) ~handling:(handling) ~flow:(tested)))) in
let no_start = ({ (tested) with gathered = (yes_flow : Kava_ownership_types.flow).gathered } : Kava_ownership_types.flow) in
let no_flow = (or_fault ((expression ~code:(no) ~handling:(handling) ~flow:(no_start)))) in
(Kava_ownership_paths.either (yes_flow) (no_flow))
end)
| Roc_shaped_ast.Assign (target, operator, given, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 805) *)
at) -> ((assignment ~code:(({ target = target; operator = operator; given = given; at = at } : expression_walked_at_given_operator_target)) ~flow:(flow)))
| Roc_shaped_ast.Update (target, _, _, updated_at) -> ((match target with
| Roc_shaped_ast.To_name (name, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 811) *)
at) -> (begin
let read = (or_fault ((Kava_ownership_names.name_used (({ name = name; slot = slot; at = at; handling = Kava_ownership_types.Lent } : Kava_ownership_names.name_used_argument)) (flow)))) in
(or_fault ((Kava_ownership_names.name_assigned (({ name = name; slot = slot; at = at } : Kava_ownership_names.name_assigned_argument)) (read))))
end)
| Roc_shaped_ast.To_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 815) *)
object_, _) -> (begin
(or_fault ((Kava_ownership_holds.change_met ~object_:(object_) ~change:("this update") ~at:(updated_at) (flow))));
(or_fault ((expression ~code:(object_) ~handling:(Kava_ownership_types.Lent) ~flow:(flow))))
end)
| Roc_shaped_ast.To_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 822) *)
object_, key) -> (begin
(or_fault ((Kava_ownership_holds.change_met ~object_:(object_) ~change:("this update") ~at:(updated_at) (flow))));
(operands ~code:((object_, key)) ~handlings:((Kava_ownership_types.Lent, Kava_ownership_types.Lent)) ~flow:(flow))
end)))
| Roc_shaped_ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 834) *)
object_, _, _) -> ((or_fault ((expression ~code:(object_) ~handling:(Kava_ownership_types.Lent) ~flow:(flow)))))
| Roc_shaped_ast.Optional_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 835) *)
object_, _, _) -> ((or_fault ((expression ~code:(object_) ~handling:(Kava_ownership_types.Lent) ~flow:(flow)))))
| Roc_shaped_ast.Index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 840) *)
object_, key, _) -> ((operands ~code:((object_, key)) ~handlings:((Kava_ownership_types.Lent, Kava_ownership_types.Lent)) ~flow:(flow)))
| Roc_shaped_ast.Optional_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 845) *)
object_, key, _) -> ((operands ~code:((object_, key)) ~handlings:((Kava_ownership_types.Lent, Kava_ownership_types.Lent)) ~flow:(flow)))
| Roc_shaped_ast.Call (callee, arguments, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 850) *)
at) -> ((call ~code:(({ callee = callee; arguments = arguments; at = at } : expression_walked_arguments_at_callee)) ~flow:(flow)))
| Roc_shaped_ast.Optional_call (Roc_shaped_ast.Member (_, "take", 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 855) *)
at), _, _) -> (begin
let why = "a `take` is called with its arguments at once: write `m.take(k)`" in
(raise (Fault ((Kava_ownership_names.fault_at (at) (why)))))
end)
| Roc_shaped_ast.Optional_call (callee, arguments, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 862) *)
at) -> ((call ~code:(({ callee = callee; arguments = arguments; at = at } : expression_walked_arguments_at_callee)) ~flow:(flow)))
| Roc_shaped_ast.Chain (chain) -> ((or_fault ((expression ~code:(chain) ~handling:(handling) ~flow:(flow)))))
| Roc_shaped_ast.Function (definition) -> ((function_made ~code:(definition) ~flow:(flow) ~lent_items:(Kava_ownership_types.No_items)))
| Roc_shaped_ast.Destructure (pattern, given, _) -> (begin
let read = (or_fault ((expression ~code:(given) ~handling:(Kava_ownership_types.Moved) ~flow:(flow)))) in
(pattern_bound ~code:(pattern) ~flow:(read))
end)
| Roc_shaped_ast.New (callee, arguments, _) -> (begin
let read = (or_fault ((expression ~code:(callee) ~handling:(Kava_ownership_types.Lent) ~flow:(flow)))) in
(elements ~codes:(arguments) ~handling:(Kava_ownership_types.Kept) ~flow:(read))
end)
| Roc_shaped_ast.Instance (_, methods) -> ((or_fault ((expression ~code:(methods) ~handling:(Kava_ownership_types.Moved) ~flow:(flow)))))
| Roc_shaped_ast.Instance_of (given, 
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 889) *)
class_, _, _) -> ((operands ~code:((given, class_)) ~handlings:((Kava_ownership_types.Lent, Kava_ownership_types.Lent)) ~flow:(flow)))
| _ -> (flow))

(* port-suspect 4 long-function: 126 lines (Roc line 954) *)
and assignment ~code:(code) ~flow:(flow) : Kava_ownership_types.flow =
begin
let ({ target = target; operator = operator; given = given; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 955) *)
at; _ } : expression_walked_at_given_operator_target) = code in
let given_handling = (match operator with
| Roc_shaped_ast.Combine (_) -> (Kava_ownership_types.Lent)
| _ -> (Kava_ownership_types.Moved)) in
(match target with
| Roc_shaped_ast.To_name (name, slot, name_at) -> (begin
let named = ({ name = name; slot = slot; at = name_at } : Kava_ownership_names.name_assigned_argument) in
let owned = (Kava_ownership_names.owned_variable (slot) (flow)) in
let is_owned = (match owned with
| Some (_) -> (true)
| None -> (false)) in
let is_self = (fun appended ->
(match owned with
| Some (variable) -> ((Kava_ownership_handlings.names_variable ~code:(appended) ~variable:(variable) ((flow : Kava_ownership_types.flow).walk)))
| None -> (false))) in
(match (operator, given) with
| (Roc_shaped_ast.Set, Roc_shaped_ast.Binary (Roc_shaped_ast.Add, Roc_shaped_ast.Name (appended, appended_slot, appended_at), piece, operator_at)) when (is_self (Roc_shaped_ast.Name (appended, appended_slot, appended_at))) -> (begin
let append = ({ name = (Kava_ownership_types.place_of (appended_at)); operator = (Kava_ownership_types.place_of (operator_at)); form = Kava_ownership_types.Plus } : Kava_ownership_types.append) in
(owned_append (({ name = named; appended_at = appended_at; piece = piece; append = append } : owned_append_argument)) (flow))
end)
| (Roc_shaped_ast.Combine (Roc_shaped_ast.Add), _) when is_owned -> (begin
let append = ({ name = (Kava_ownership_types.place_of (name_at)); operator = (Kava_ownership_types.place_of (at)); form = Kava_ownership_types.Plus_assign } : Kava_ownership_types.append) in
(owned_append (({ name = named; appended_at = name_at; piece = given; append = append } : owned_append_argument)) (flow))
end)
| (Roc_shaped_ast.Set, _) -> (begin
let given_flow = (or_fault ((expression ~code:(given) ~handling:(Kava_ownership_types.Moved) ~flow:(flow)))) in
(or_fault ((Kava_ownership_names.name_assigned (named) (given_flow))))
end)
| (Roc_shaped_ast.Combine (_), _) -> (begin
let read = (or_fault ((Kava_ownership_names.name_used (({ name = name; slot = slot; at = name_at; handling = Kava_ownership_types.Lent } : Kava_ownership_names.name_used_argument)) (flow)))) in
let given_flow = (or_fault ((expression ~code:(given) ~handling:(Kava_ownership_types.Lent) ~flow:(read)))) in
(or_fault ((Kava_ownership_names.name_assigned (named) (given_flow))))
end)
| (Roc_shaped_ast.Logically (_), _) -> (begin
let read = (or_fault ((Kava_ownership_names.name_used (({ name = name; slot = slot; at = name_at; handling = Kava_ownership_types.Test } : Kava_ownership_names.name_used_argument)) (flow)))) in
let given_flow = (or_fault ((expression ~code:(given) ~handling:(Kava_ownership_types.Moved) ~flow:(read)))) in
let assigned = (or_fault ((Kava_ownership_names.name_assigned (named) (given_flow)))) in
(Kava_ownership_paths.either (read) (assigned))
end))
end)
| Roc_shaped_ast.To_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1056) *)
object_, _) -> (begin
(or_fault ((Kava_ownership_holds.change_met ~object_:(object_) ~change:("this assignment") ~at:(at) (flow))));
let read = (or_fault ((expression ~code:(object_) ~handling:(Kava_ownership_types.Lent) ~flow:(flow)))) in
(or_fault ((expression ~code:(given) ~handling:(given_handling) ~flow:(read))))
end)
| Roc_shaped_ast.To_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1065) *)
object_, key) -> (begin
(or_fault ((Kava_ownership_holds.change_met ~object_:(object_) ~change:("this assignment") ~at:(at) (flow))));
let keyed = (operands ~code:((object_, key)) ~handlings:((Kava_ownership_types.Lent, Kava_ownership_types.Lent)) ~flow:(flow)) in
(or_fault ((expression ~code:(given) ~handling:(given_handling) ~flow:(keyed))))
end))
end

and operands ~code:(code) ~handlings:(handlings) ~flow:(flow) : Kava_ownership_types.flow =
begin
let (left, right) = code in
let (left_handling, right_handling) = handlings in
let read = (or_fault ((expression ~code:(left) ~handling:(left_handling) ~flow:(flow)))) in
(or_fault ((expression ~code:(right) ~handling:(right_handling) ~flow:(read))))
end

and owned_append (made : owned_append_argument) (flow : Kava_ownership_types.flow) : Kava_ownership_types.flow =
begin
let ({ name = name; appended_at = appended_at; piece = piece; append = append; _ } : owned_append_argument) = made in
let used = ({ name = (name : Kava_ownership_names.name_assigned_argument).name; slot = (name : Kava_ownership_names.name_assigned_argument).slot; at = appended_at; handling = Kava_ownership_types.Lent } : Kava_ownership_names.name_used_argument) in
let read = (or_fault ((Kava_ownership_names.name_used (used) (flow)))) in
let pieced = (or_fault ((expression ~code:(piece) ~handling:(Kava_ownership_types.Lent) ~flow:(read)))) in
let assigned = (or_fault ((Kava_ownership_names.name_assigned (name) (pieced)))) in
(Kava_ownership_names.with_append (assigned) (append))
end

(* port-suspect 4 long-function: 106 lines (Roc line 1091) *)
and call ~code:(code) ~flow:(flow) : Kava_ownership_types.flow =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 1091) *)
let exception Early_return of Kava_ownership_types.flow in
try
begin
let ({ callee = callee; arguments = arguments; at = call_at; _ } : expression_walked_arguments_at_callee) = code in
let called = (match callee with
| Roc_shaped_ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1094) *)
object_, 
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 1094) *)
method_, _) -> (begin
let object_handling = (if (Rlist.contains ~eq:Rstr.is_eq (Kava_ownership_handlings.self_giving_methods) (method_)) then (begin
Kava_ownership_types.Kept
end)
else (begin
Kava_ownership_types.Lent
end)) in
(or_fault ((expression ~code:(object_) ~handling:(object_handling) ~flow:(flow))))
end)
| _ -> ((or_fault ((expression ~code:(callee) ~handling:(Kava_ownership_types.Lent) ~flow:(flow)))))) in
let is_log = (Kava_ownership_handlings.is_console_log (callee)) in
(or_fault ((Kava_ownership_holds.method_change_met (callee) (called))));
let flow' = ref ((or_fault ((Kava_ownership_holds.take_met ~callee:(callee) ~call_at:(call_at) ~flow:(called))))) in
let visiting = (Kava_ownership_holds.visiting_of ~callee:(callee) ~count:((Rlist.len (arguments))) (flow)) in
let number = ref (0) in
Rlist.iter (arguments) (fun argument ->
begin
flow' := (match (argument, visiting) with
| (Roc_shaped_ast.Spread (tree, _), _) when is_log -> ((or_fault ((expression ~code:(tree) ~handling:(Kava_ownership_types.Lent) ~flow:(!flow')))))
| (Roc_shaped_ast.Spread (tree, _), _) -> ((spread_walked ~code:(tree) ~flow:(!flow')))
| (Roc_shaped_ast.Single (Roc_shaped_ast.Function (definition)), Kava_ownership_holds.Visits (items)) when (U64.is_eq (!number) (0)) -> (begin
(function_made ~code:(definition) ~flow:(!flow') ~lent_items:(Kava_ownership_types.Items (items)))
end)
| (Roc_shaped_ast.Single (tree), Kava_ownership_holds.Visits (items)) when (U64.is_eq (!number) (0)) -> (begin

(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 1128) *)
let method_ = (match callee with
| Roc_shaped_ast.Member (_, named, _) -> (named)
| _ -> ("the method")) in
let container = ((items : Kava_ownership_types.items_callback).container : Kava_ownership_types.container).name in
let in_place = "its use of each item can be held" in
let callback = ("`" ^ (container) ^ "." ^ (method_) ^ "`'s callback") in
let written = ((callback) ^ " must be written in place, so " ^ (in_place)) in

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1136) *)
let at = (match (Kava_ownership_holds.first_place (tree)) with
| Ok (place) -> (place)
| Error (Kava_ownership_names.Unplaced) -> (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1138) *)
(match (Kava_ownership_holds.first_place (callee)) with Ok value -> value | Error _ -> call_at))) in
let fix = ("write `" ^ (container) ^ "." ^ (method_) ^ "((item) => ...)`") in
(raise (Fault ((Kava_ownership_names.fault_at (at) (((written) ^ ": " ^ (fix)))))))
end)
| (Roc_shaped_ast.Single (tree), _) -> (begin
let place = (match (Kava_ownership_holds.first_place (tree)) with
| Ok (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1145) *)
at) -> (Some (at))
| Error (Kava_ownership_names.Unplaced) -> (None)) in
let hold = (match place with
| Some (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1149) *)
at) -> ((Kava_ownership_names.argument_hold ((flow : Kava_ownership_types.flow).walk) (at)))
| None -> (Kava_checks.Shared)) in
let parameter = (Kava_ownership_handlings.parameter_of ~callee:(callee) ~number:(!number) (flow)) in
let nowhere = "KavaOwnershipWalk.call: a refused call's callee is a name" in
let refused = (fun why ->
begin
let refused_at = (match place with
| Some (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1160) *)
at) -> (at)
| None -> (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1161) *)
(match (Kava_ownership_holds.first_place (callee)) with Ok value -> value | Error _ -> (Crash.crash nowhere)))) in
Error ((Kava_ownership_names.fault_at (refused_at) (why)))
end) in
let handling = (match (Kava_ownership_handlings.argument_handling ~tree:(tree) ~hold:(hold) ~parameter:(parameter) (is_log)) with
| Ok (found) -> (found)
| Error (why) -> ((raise (Early_return ((or_fault ((refused (why))))))))) in
let lent_variable = (match (hold, tree) with
| (Kava_checks.In_out, Roc_shaped_ast.Name (_, slot, _)) -> ((Kava_ownership_names.variable_of ((flow : Kava_ownership_types.flow).walk) (slot)))
| _ -> (Error (Kava_ownership_names.Unplaced))) in
(match lent_variable with
| Ok (variable) -> (begin
let twice = ({ callee = callee; arguments = arguments; number = !number; variable = variable } : Kava_ownership_handlings.is_lent_twice_argument) in
(if (Kava_ownership_handlings.is_lent_twice (twice) ((flow : Kava_ownership_types.flow).walk)) then (begin
let written = (match tree with
| Roc_shaped_ast.Name (name, _, _) -> (name)
| _ -> ("the argument")) in
let again = "is lent for change in this call, and used in it again" in
raise (Early_return ((or_fault ((refused (("`" ^ (written) ^ "` " ^ (again))))))))
end))
end)
| Error (Kava_ownership_names.Unplaced) -> (()));
(or_fault ((expression ~code:(tree) ~handling:(handling) ~flow:(!flow'))))
end));
number := ((!number) + (1));
()
end);
!flow'
end
with Early_return value -> value

(* port-suspect 4 long-function: 89 lines (Roc line 535) *)
and function_made ~code:(code) ~flow:(flow) ~lent_items:(visited) : Kava_ownership_types.flow =
begin
let outer_path = (flow : Kava_ownership_types.flow).path in
let outer_walk = (flow : Kava_ownership_types.flow).walk in
let is_here = (fun fact ->
(Kava_ownership_types.is_place ((code : Roc_shaped_ast.function_definition).function_position) (({ line = (fact : Kava_ownership_types.facts_parameters).line; column = (fact : Kava_ownership_types.facts_parameters).column } : Lexer.source_position)))) in
let matched_fact = (Rlist.find_first (((outer_walk : Kava_ownership_types.walk).facts : Kava_ownership_types.facts).parameters) (is_here)) in
let ({ flow = entered_flow; serial = serial; _ } : Kava_ownership_scopes.scope_entered_result) = (Kava_ownership_scopes.scope_entered (flow)) in
let ({ path = _; gathered = gathered; walk = entered_walk; _ } : Kava_ownership_types.flow) = entered_flow in
let outer_captured = (gathered : Kava_ownership_types.gathered).captured in
let before_matched = (gathered : Kava_ownership_types.gathered).matched in
let emptied = ({ (gathered) with captured = Rlist.empty; matched = Rlist.empty } : Kava_ownership_types.gathered) in
let (holds, shapes, matched) = (match matched_fact with
| Ok (fact) -> (((fact : Kava_ownership_types.facts_parameters).holds, (fact : Kava_ownership_types.facts_parameters).shapes, (Rlist.append (before_matched) (({ line = (fact : Kava_ownership_types.facts_parameters).line; column = (fact : Kava_ownership_types.facts_parameters).column } : Lexer.source_position)))))
| Error (No_match) -> ((Rlist.empty, Rlist.empty, before_matched))) in
let tracking = ({ definition = code; holds = holds; shapes = shapes; serial = serial; lent_items = visited } : Kava_ownership_scopes.parameters_tracked_argument) in
let path = (Kava_ownership_scopes.parameters_tracked (tracking) (outer_path)) in
let inside = ({ path = path; gathered = ({ (emptied) with matched = matched } : Kava_ownership_types.gathered); walk = ({ (entered_walk) with function_ = serial } : Kava_ownership_types.walk) } : Kava_ownership_types.flow) in
let bound = (match (code : Roc_shaped_ast.function_definition).function_binding with
| Roc_shaped_ast.Plain -> (inside)
| Roc_shaped_ast.Patterned { items = items; rest = rest; _ } -> (begin
let flow' = ref (inside) in
Rlist.iter (items) (fun item ->
begin
flow' := (or_fault ((pattern_declared ~code:((item : Roc_shaped_ast.parameter).parameter_pattern) ~flow:(!flow'))));
()
end);
(match rest with
| Roc_shaped_ast.Rest_of (inner) -> ((or_fault ((pattern_declared ~code:(inner) ~flow:(!flow')))))
| Roc_shaped_ast.No_rest -> (!flow'))
end)) in
let out = (statements ~codes:((code : Roc_shaped_ast.function_definition).function_statements) ~flow:(bound)) in
let after = ref (({ path = outer_path; gathered = (out : Kava_ownership_types.out).gathered; walk = outer_walk } : Kava_ownership_types.flow)) in
let still = ref (outer_captured) in
Rlist.iter (((out : Kava_ownership_types.out).gathered : Kava_ownership_types.gathered).captured) (fun variable ->
begin
(match (Kava_ownership_paths.tracked_of (outer_path) (variable)) with
| Ok (tracked) when (U64.is_eq ((tracked : Kava_ownership_types.tracked).owner) ((outer_walk : Kava_ownership_types.walk).function_)) -> (begin
(match (Kava_ownership_names.spent_why ((tracked : Kava_ownership_types.tracked).name) ((tracked : Kava_ownership_types.tracked).status)) with
| Ok (()) -> (())
| Error (why) -> (begin
(raise (Fault ((Kava_ownership_names.fault_at ((code : Roc_shaped_ast.function_definition).function_position) (((why) ^ ", and the closure here would take it"))))))
end));
after := (Kava_ownership_paths.spend (!after) ~tracked:(tracked) ~line:(((code : Roc_shaped_ast.function_definition).function_position : Lexer.source_position).line));
()
end)
| _ -> ((if (not ((Rlist.contains ~eq:( = ) (!still) (variable)))) then (begin
still := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 618) *)
(Rlist.append (!still) (variable));
()
end))))
end);
({ (!after) with gathered = ({ ((!after : Kava_ownership_types.flow).gathered) with captured = !still } : Kava_ownership_types.gathered) } : Kava_ownership_types.flow)
end

and pattern_declared ~code:(code) ~flow:(flow) : (Kava_ownership_types.flow, Lexer.fault) result =
(match (begin
let walk = (flow : Kava_ownership_types.flow).walk in
let bound = (pattern_bound ~code:(code) ~flow:(({ (flow) with walk = ({ (walk) with declaring = true } : Kava_ownership_types.walk) } : Kava_ownership_types.flow))) in
({ (bound) with walk = walk } : Kava_ownership_types.flow)
end) with value -> Ok value | exception Fault error -> Error error)

(* port-suspect 4 long-function: 50 lines (Roc line 459) *)
and pattern_bound ~code:(code) ~flow:(flow) : Kava_ownership_types.flow =
(match code with
| Roc_shaped_ast.Leaf (Roc_shaped_ast.To_name (name, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 460) *)
at)) -> ((if ((flow : Kava_ownership_types.flow).walk : Kava_ownership_types.walk).declaring then (begin
(match (Kava_ownership_names.variable_of ((flow : Kava_ownership_types.flow).walk) (slot)) with
| Ok (variable) -> ((Kava_ownership_paths.with_path (flow) ((Kava_ownership_paths.renew ((flow : Kava_ownership_types.flow).path) (variable)))))
| Error (Kava_ownership_names.Unplaced) -> (flow))
end)
else (begin
(or_fault ((Kava_ownership_names.name_assigned (({ name = name; slot = slot; at = at } : Kava_ownership_names.name_assigned_argument)) (flow))))
end)))
| Roc_shaped_ast.Leaf (Roc_shaped_ast.To_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 474) *)
object_, _)) -> ((or_fault ((expression ~code:(object_) ~handling:(Kava_ownership_types.Lent) ~flow:(flow)))))
| Roc_shaped_ast.Leaf (Roc_shaped_ast.To_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 479) *)
object_, key)) -> (begin
let read = (or_fault ((expression ~code:(object_) ~handling:(Kava_ownership_types.Lent) ~flow:(flow)))) in
(or_fault ((expression ~code:(key) ~handling:(Kava_ownership_types.Lent) ~flow:(read))))
end)
| Roc_shaped_ast.Array_pattern (items, rest) -> (begin
let flow' = ref (flow) in
Rlist.iter (items) (fun item ->
begin
(match item with
| Roc_shaped_ast.Item (inner, default) -> (begin
flow' := (default_walked ~code:(default) ~flow:(!flow'));
flow' := (pattern_bound ~code:(inner) ~flow:(!flow'));
()
end)
| Roc_shaped_ast.Hole -> (()))
end);
(rest_bound ~code:(rest) ~flow:(!flow'))
end)
| Roc_shaped_ast.Object_pattern (properties, rest) -> (begin
let flow' = ref (flow) in
Rlist.iter (properties) (fun property ->
begin
flow' := (default_walked ~code:((property : Roc_shaped_ast.property_pattern).property_pattern_default) ~flow:(!flow'));
flow' := (pattern_bound ~code:((property : Roc_shaped_ast.property_pattern).property_pattern_pattern) ~flow:(!flow'));
()
end);
(rest_bound ~code:(rest) ~flow:(!flow'))
end))

and default_walked ~code:(code) ~flow:(flow) : Kava_ownership_types.flow =
(match code with
| Roc_shaped_ast.Defaulted (tree) -> ((or_fault ((expression ~code:(tree) ~handling:(Kava_ownership_types.Moved) ~flow:(flow)))))
| Roc_shaped_ast.No_default -> (flow))

and rest_bound ~code:(code) ~flow:(flow) : Kava_ownership_types.flow =
(match code with
| Roc_shaped_ast.Rest_of (inner) -> ((pattern_bound ~code:(inner) ~flow:(flow)))
| Roc_shaped_ast.No_rest -> (flow))

and spread_walked ~code:(code) ~flow:(flow) : Kava_ownership_types.flow =
begin
(match (Kava_ownership_holds.held_of (code) (flow)) with
| Some (held) when (not ((Kava_ownership_holds.are_items_values ((held : Kava_ownership_types.reached).shape)))) -> (begin

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 664) *)
let at = (Kava_ownership_holds.reach_start (code)) in
let name = ((held : Kava_ownership_types.reached).root : Kava_ownership_types.tracked).name in
let copies = ("`..." ^ (name) ^ "` copies `" ^ (name) ^ "`'s items into another value") in
let shares = ((copies) ^ ", which would share them") in
let fix = ("hand `" ^ (name) ^ "` over whole, or take each item out (`" ^ (name) ^ ".take(...)`)") in
(raise (Fault ((Kava_ownership_names.fault_at (at) (((shares) ^ ": " ^ (fix)))))))
end)
| _ -> (();
(or_fault ((expression ~code:(code) ~handling:(Kava_ownership_types.Lent) ~flow:(flow))))))
end

and elements ~codes:(codes) ~handling:(handling) ~flow:(flow) : Kava_ownership_types.flow =
begin
let flow' = ref (flow) in
Rlist.iter (codes) (fun item ->
begin
flow' := (match item with
| Roc_shaped_ast.Single (tree) -> ((or_fault ((expression ~code:(tree) ~handling:(handling) ~flow:(!flow')))))
| Roc_shaped_ast.Spread (tree, _) -> ((spread_walked ~code:(tree) ~flow:(!flow'))));
()
end);
!flow'
end

and expressions ~codes:(codes) ~handling:(handling) ~flow:(flow) : Kava_ownership_types.flow =
begin
let flow' = ref (flow) in
Rlist.iter (codes) (fun tree ->
begin
flow' := (or_fault ((expression ~code:(tree) ~handling:(handling) ~flow:(!flow'))));
()
end);
!flow'
end

and item_loop_out ~code:(code) ~flow:(flow) : Kava_ownership_types.out =
begin
let walked = (or_fault ((expression ~code:((code : Roc_shaped_ast.for_of_loop).for_of_iterable) ~handling:(Kava_ownership_types.Lent) ~flow:(flow)))) in
let entered = (Kava_ownership_scopes.scope_entered (walked)) in
let items = (match (Kava_ownership_holds.held_of ((code : Roc_shaped_ast.for_of_loop).for_of_iterable) (flow)) with
| Some (held) when (not ((Kava_ownership_holds.are_items_values ((held : Kava_ownership_types.reached).shape)))) -> ((Kava_ownership_types.Items { numbers = Rlist.empty; container = ({ name = ((held : Kava_ownership_types.reached).root : Kava_ownership_types.tracked).name; variable = ((held : Kava_ownership_types.reached).root : Kava_ownership_types.tracked).variable } : Kava_ownership_types.container); shape = (Kava_ownership_holds.reached_shape ((held : Kava_ownership_types.reached).shape) (Kava_ownership_types.Item)) }))
| _ -> (Kava_ownership_types.No_items)) in
let pass = (fun head ->
let exception Early_return of (Kava_ownership_types.pass, Lexer.fault) result in
try
begin
let declared = (match (pattern_declared ~code:((code : Roc_shaped_ast.for_of_loop).for_of_pattern) ~flow:(head)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let bound = (match items with
| Kava_ownership_types.Items (lent) -> ((Kava_ownership_scopes.items_declared (({ code = (code : Roc_shaped_ast.for_of_loop).for_of_pattern; container = (lent : Kava_ownership_types.items_callback).container; shape = (lent : Kava_ownership_types.items_callback).shape } : Kava_ownership_scopes.items_declared_argument)) (declared)))
| Kava_ownership_types.No_items -> (declared)) in
let body = (match (statement ~code:((code : Roc_shaped_ast.for_of_loop).for_of_body) ~flow:(bound)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
Ok (({ leaving_paths = (Rlist.of_list [ (head : Kava_ownership_types.flow).path ]); back_paths = (Kava_ownership_paths.falls_paths (body)); out = body } : Kava_ownership_types.pass))
end
with Early_return value -> value) in
let out = (or_fault ((Kava_ownership_paths.loop_out ~entry_flow:((entered : Kava_ownership_scopes.scope_entered_result).flow) ~labels:((code : Roc_shaped_ast.for_of_loop).for_of_labels) ~pass:(pass)))) in
(Kava_ownership_paths.prune_out (out) ((entered : Kava_ownership_scopes.scope_entered_result).serial))
end

(* port-suspect 4 long-function: 54 lines (Roc line 224) *)
and stepped_loop_out ~code:(code) ~flow:(flow) : Kava_ownership_types.out =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 224) *)
let exception Early_return of Kava_ownership_types.out in
try
begin
let entered = (Kava_ownership_scopes.scope_entered (flow)) in
let labels = (code : Roc_shaped_ast.for_loop).for_labels in
let started = (or_fault ((statement ~code:((code : Roc_shaped_ast.for_loop).for_init) ~flow:((entered : Kava_ownership_scopes.scope_entered_result).flow)))) in
let begun = (match (Kava_ownership_paths.next_flow (started) (((entered : Kava_ownership_scopes.scope_entered_result).flow : Kava_ownership_types.flow).walk)) with
| Kava_ownership_paths.Reached (next) -> (next)
| Kava_ownership_paths.Unreached -> ((raise (Early_return ((Kava_ownership_paths.prune_out (started) ((entered : Kava_ownership_scopes.scope_entered_result).serial))))))) in
let pass = (fun head ->
let exception Early_return of (Kava_ownership_types.pass, Lexer.fault) result in
try
begin
let tested = (match (code : Roc_shaped_ast.for_loop).for_test with
| Roc_shaped_ast.Tested (tree) -> ((match (expression ~code:(tree) ~handling:(Kava_ownership_types.Test) ~flow:(head)) with Ok value -> value | Error error -> raise (Early_return (Error error))))
| Roc_shaped_ast.Always -> (head)) in
let body = (match (statement ~code:((code : Roc_shaped_ast.for_loop).for_body) ~flow:(tested)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let reached = (Rlist.concat ((Kava_ownership_paths.falls_paths (body))) ((Kava_ownership_paths.continue_paths (labels) ((body : Kava_ownership_types.out).jumps)))) in
let leaving = (match (code : Roc_shaped_ast.for_loop).for_test with
| Roc_shaped_ast.Tested (_) -> ((Rlist.of_list [ (tested : Kava_ownership_types.flow).path ]))
| Roc_shaped_ast.Always -> (Rlist.empty)) in
let kept_jumps = (Kava_ownership_paths.jumps_kept (labels) ((body : Kava_ownership_types.out).jumps)) in
(match (Kava_ownership_paths.join_falls (reached)) with
| Some (path) -> (begin
let before_step = ({ (head) with path = path; gathered = (body : Kava_ownership_types.out).gathered } : Kava_ownership_types.flow) in
let stepped = (match (code : Roc_shaped_ast.for_loop).for_update with
| Roc_shaped_ast.Updated (tree) -> ((match (expression ~code:(tree) ~handling:(Kava_ownership_types.Lent) ~flow:(before_step)) with Ok value -> value | Error error -> raise (Early_return (Error error))))
| Roc_shaped_ast.No_update -> (before_step)) in
let kept = ({ (body) with jumps = kept_jumps; gathered = (stepped : Kava_ownership_types.flow).gathered } : Kava_ownership_types.out) in
Ok (({ leaving_paths = leaving; back_paths = (Rlist.of_list [ (stepped : Kava_ownership_types.flow).path ]); out = kept } : Kava_ownership_types.pass))
end)
| None -> (Ok (({ leaving_paths = leaving; back_paths = Rlist.empty; out = ({ (body) with jumps = kept_jumps } : Kava_ownership_types.out) } : Kava_ownership_types.pass))))
end
with Early_return value -> value) in
let out = (or_fault ((Kava_ownership_paths.loop_out ~entry_flow:(begun) ~labels:(labels) ~pass:(pass)))) in
(Kava_ownership_paths.prune_out (out) ((entered : Kava_ownership_scopes.scope_entered_result).serial))
end
with Early_return value -> value

(* port-suspect 4 long-function: 56 lines (Roc line 382) *)
and switch_statement ~code:(code) ~flow:(flow) : Kava_ownership_types.out =
begin
let compared = (or_fault ((expression ~code:((code : Roc_shaped_ast.switch_statement).switch_discriminant) ~handling:(Kava_ownership_types.Lent) ~flow:(flow)))) in
let (start, serial) = (match (code : Roc_shaped_ast.switch_statement).switch_scope with
| Roc_shaped_ast.Scoped (_) -> (begin
let entered = (Kava_ownership_scopes.scope_entered (compared)) in
((entered : Kava_ownership_scopes.scope_entered_result).flow, Some ((entered : Kava_ownership_scopes.scope_entered_result).serial))
end)
| Roc_shaped_ast.Unscoped -> ((compared, None))) in
let tests = ref (start) in
Rlist.iter ((code : Roc_shaped_ast.switch_statement).switch_cases) (fun each ->
begin
(match (each : Roc_shaped_ast.case).case_test with
| Some (tree) -> (begin
tests := (or_fault ((expression ~code:(tree) ~handling:(Kava_ownership_types.Lent) ~flow:(!tests))));
()
end)
| None -> (()))
end);
let falling = ref (Rlist.empty) in
let jumps = ref (Rlist.empty) in
let gathered = ref ((!tests : Kava_ownership_types.flow).gathered) in
Rlist.iter ((code : Roc_shaped_ast.switch_statement).switch_cases) (fun each ->
begin
let entry = (Kava_ownership_paths.join_all ((!tests : Kava_ownership_types.flow).path) (!falling)) in
let out = (statements ~codes:((each : Roc_shaped_ast.case).case_statements) ~flow:(({ (!tests) with path = entry; gathered = !gathered } : Kava_ownership_types.flow))) in
falling := (Kava_ownership_paths.falls_paths (out));
jumps := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 414) *)
(Rlist.concat (!jumps) ((out : Kava_ownership_types.out).jumps));
gathered := (out : Kava_ownership_types.out).gathered;
()
end);
let is_default = (fun each ->
(match (each : Roc_shaped_ast.case).case_test with
| None -> (true)
| Some (_) -> (false))) in
let is_mine = (fun jump ->
(((((jump : Kava_ownership_types.jump).kind) = (Kava_ownership_types.Breaks))) && ((((jump : Kava_ownership_types.jump).label) = (Roc_shaped_ast.Unlabelled))))) in
let leaving = (Rlist.concat (!falling) ((Rlist.map ((Rlist.keep_if (!jumps) (is_mine))) ((fun jump ->
(jump : Kava_ownership_types.jump).path))))) in
let all_leaving = (if (Rlist.any ((code : Roc_shaped_ast.switch_statement).switch_cases) (is_default)) then (begin
leaving
end)
else (begin
(Rlist.append (leaving) ((!tests : Kava_ownership_types.flow).path))
end)) in
let out = (let evaluated_1 = (Kava_ownership_paths.join_falls (all_leaving)) in
let evaluated_2 = (Rlist.drop_if (!jumps) (is_mine)) in
({ falls = evaluated_1; jumps = evaluated_2; gathered = !gathered } : Kava_ownership_types.out)) in
(match serial with
| Some (number) -> ((Kava_ownership_paths.prune_out (out) (number)))
| None -> (out))
end

(* port-suspect 4 long-function: 54 lines (Roc line 323) *)
and try_statement ~code:(code) ~flow:(flow) : Kava_ownership_types.out =
begin
let tried = (or_fault ((block ~code:((code : Roc_shaped_ast.try_statement).block) ~flow:(flow)))) in
let caught = (Kava_ownership_paths.caught_path ~tried:(tried) ~flow:(flow)) in
let handled = (match (code : Roc_shaped_ast.try_statement).handler with
| Roc_shaped_ast.Caught (clause) -> (begin
let caught_flow = ({ (flow) with path = caught; gathered = (tried : Kava_ownership_types.out).gathered } : Kava_ownership_types.flow) in
let out = (match (clause : Roc_shaped_ast.catch_clause).catch_parameter with
| Some (bound) -> (begin
let entered = (Kava_ownership_scopes.scope_entered (caught_flow)) in
let given = (or_fault ((pattern_declared ~code:(bound) ~flow:((entered : Kava_ownership_scopes.scope_entered_result).flow)))) in
let inside = (or_fault ((block ~code:((clause : Roc_shaped_ast.catch_clause).catch_body) ~flow:(given)))) in
(Kava_ownership_paths.prune_out (inside) ((entered : Kava_ownership_scopes.scope_entered_result).serial))
end)
| None -> ((or_fault ((block ~code:((clause : Roc_shaped_ast.catch_clause).catch_body) ~flow:(caught_flow)))))) in
let paths = (Rlist.concat ((Kava_ownership_paths.falls_paths (tried))) ((Kava_ownership_paths.falls_paths (out)))) in
({ falls = (Kava_ownership_paths.join_falls (paths)); jumps = (Rlist.concat ((tried : Kava_ownership_types.out).jumps) ((out : Kava_ownership_types.out).jumps)); gathered = (out : Kava_ownership_types.out).gathered } : Kava_ownership_types.out)
end)
| Roc_shaped_ast.Uncaught -> (tried)) in
(match (code : Roc_shaped_ast.try_statement).finalizer with
| Some (final_block) -> (begin
let jumped = (Rlist.map ((handled : Kava_ownership_types.out).jumps) ((fun jump ->
(jump : Kava_ownership_types.jump).path))) in
let every = (Rlist.concat ((Kava_ownership_paths.falls_paths (handled))) (jumped)) in
let start = ({ (flow) with path = (Kava_ownership_paths.join_all (caught) (every)); gathered = (handled : Kava_ownership_types.out).gathered } : Kava_ownership_types.flow) in
let final_out = (or_fault ((block ~code:(final_block) ~flow:(start)))) in
let falls = (match ((handled : Kava_ownership_types.out).falls, (final_out : Kava_ownership_types.out).falls) with
| (Some (_), Some (path)) -> (Some (path))
| _ -> (None)) in
let jumps = (Rlist.concat ((handled : Kava_ownership_types.out).jumps) ((final_out : Kava_ownership_types.out).jumps)) in
({ falls = falls; jumps = jumps; gathered = (final_out : Kava_ownership_types.out).gathered } : Kava_ownership_types.out)
end)
| None -> (handled))
end

(* port-suspect 4 long-function: 46 lines (Roc line 173) *)
and while_statement ~code:(code) ~flow:(flow) : Kava_ownership_types.out =
begin
let labels = (code : Roc_shaped_ast.while_loop).while_labels in
let pass = (fun head ->
let exception Early_return of (Kava_ownership_types.pass, Lexer.fault) result in
try
(match (code : Roc_shaped_ast.while_loop).while_order with
| Roc_shaped_ast.Test_first -> (begin
let tested = (match (expression ~code:((code : Roc_shaped_ast.while_loop).while_test) ~handling:(Kava_ownership_types.Test) ~flow:(head)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let out = (match (statement ~code:((code : Roc_shaped_ast.while_loop).while_body) ~flow:(tested)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
Ok (({ leaving_paths = (Rlist.of_list [ (tested : Kava_ownership_types.flow).path ]); back_paths = (Kava_ownership_paths.falls_paths (out)); out = out } : Kava_ownership_types.pass))
end)
| Roc_shaped_ast.Test_after -> (begin
let out = (match (statement ~code:((code : Roc_shaped_ast.while_loop).while_body) ~flow:(head)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let reached = (Rlist.concat ((Kava_ownership_paths.falls_paths (out))) ((Kava_ownership_paths.continue_paths (labels) ((out : Kava_ownership_types.out).jumps)))) in
(match (Kava_ownership_paths.join_falls (reached)) with
| Some (path) -> (begin
let before_test = ({ (head) with path = path; gathered = (out : Kava_ownership_types.out).gathered } : Kava_ownership_types.flow) in
let tested = (match (expression ~code:((code : Roc_shaped_ast.while_loop).while_test) ~handling:(Kava_ownership_types.Test) ~flow:(before_test)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let kept = ({ (out) with jumps = (Kava_ownership_paths.jumps_kept (labels) ((out : Kava_ownership_types.out).jumps)); gathered = (tested : Kava_ownership_types.flow).gathered } : Kava_ownership_types.out) in
Ok (({ leaving_paths = (Rlist.of_list [ (tested : Kava_ownership_types.flow).path ]); back_paths = (Rlist.of_list [ (tested : Kava_ownership_types.flow).path ]); out = kept } : Kava_ownership_types.pass))
end)
| None -> (Ok (({ leaving_paths = Rlist.empty; back_paths = Rlist.empty; out = out } : Kava_ownership_types.pass))))
end))
with Early_return value -> value) in
(or_fault ((Kava_ownership_paths.loop_out ~entry_flow:(flow) ~labels:(labels) ~pass:(pass))))
end
