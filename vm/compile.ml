(* Cut over from the transpiler's output for js/roc/Compile.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type breakable_kind = 
(* port-suspect 2 anonymous-union-type: named for the union in Breakable's field kind (Roc line 104) *)
Loop | Switch | Labelled

type breakable = { kind : breakable_kind; labels : int Rlist.t; tries : int }

type capture = { scope : int; index : int; slot : int; 
(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 131) *)
from : int }

type function_ = { slots : int; captures : capture Rlist.t; entry : Bytecode.entry Rlist.t; declarations : Bytecode.declaration Rlist.t }

type scope = { level : int; places : Bytecode.program_frame_declared Rlist.t; kinds : Bytecode.kind Rlist.t; ready : bool Rlist.t }

type try_region_handler = 
(* port-suspect 2 anonymous-union-type: named for the union in TryRegion's field handler (Roc line 109) *)
Waiting | Gone

type try_region = { handler : try_region_handler; finally : Ast.block option; scopes : int }

type state = { codes : Bytecode.code Rlist.t; functions : function_ Rlist.t; scopes : scope Rlist.t; breakables : breakable Rlist.t; tries : try_region Rlist.t }

type pattern_binding_how = 
(* port-suspect 2 anonymous-union-type: named for the union in PatternBinding's field how (Roc line 114) *)
Declaring | Assigning

type pattern_binding = { how : pattern_binding_how; origin : Value_rules.origin; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 114) *)
at : Lexer.source_position }

type emitted = Emitted_ops.emitted = Do of Bytecode.op | Exit of int | Next of int | Short

type compiled = { state : state; ops : Emitted_ops.t }

type reached = Own of { place : Bytecode.program_frame_declared; kind : Bytecode.kind; ready : bool } | Captured of { slot : int; kind : Bytecode.kind } | Builtin of int | Undeclared

type layout_boxes = 
(* port-suspect 2 anonymous-union-type: named for the union in Layout's field boxes (Roc line 171) *)
At_call | At_entry

type layout = { names : Rstr.t Rlist.t; kinds : Bytecode.kind Rlist.t; parameters : int; capture : bool; boxes : layout_boxes }

type assignment = { target : Ast.target; operator : Ast.assignment_operator; value : Ast.expression; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1465) *)
at : Lexer.source_position }

type program_error = 
(* port-suspect 2 anonymous-union-type: named for the union program takes as error (Roc line 46) *)
Unsupported of Rstr.t

type finished_code_argument = 
(* port-suspect 2 anonymous-record-type: named for the record finished_code takes as argument (Roc line 201) *)
{ ops : Emitted_ops.t; arguments : Bytecode.arguments; form : Ast.form }

type with_hidden_slots_result = 
(* port-suspect 2 anonymous-record-type: named for the record with_hidden_slots takes as result (Roc line 306) *)
{ state : state; slot : int }

type reached_of_result = 
(* port-suspect 2 anonymous-record-type: named for the record reached_of takes as result (Roc line 333) *)
{ state : state; reached : reached }

type capture_slot_argument = 
(* port-suspect 2 anonymous-record-type: named for the record capture_slot takes as argument (Roc line 358) *)
{ level : int; scope : int; index : int }

type resolved_next = 
(* port-suspect 2 anonymous-union-type: named for the union resolved takes as next (Roc line 404) *)
int option

type resolved_argument = 
(* port-suspect 2 anonymous-record-type: named for the record resolved takes as argument (Roc line 404) *)
{ offset : int; exit : int; next : resolved_next; target : int }

type breakable_entered_result = 
(* port-suspect 2 anonymous-record-type: named for the record breakable_entered takes as result (Roc line 418) *)
{ state : state; target : int }

type breakable_entered_argument = 
(* port-suspect 2 anonymous-record-type: named for the record breakable_entered takes as argument (Roc line 418) *)
{ kind : breakable_kind; labels : int Rlist.t }

type exit_target_leaving = 
(* port-suspect 2 anonymous-union-type: named for the union exit_target takes as leaving (Roc line 431) *)
Breaking | Continuing

type exit_target_argument = 
(* port-suspect 2 anonymous-record-type: named for the record exit_target takes as argument (Roc line 431) *)
{ leaving : exit_target_leaving; label : Ast.label option }

type name_declared_argument = 
(* port-suspect 2 anonymous-record-type: named for the record name_declared takes as argument (Roc line 513) *)
{ slot : Ast.slot; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 513) *)
at : Lexer.source_position }

type function_made_result = 
(* port-suspect 2 anonymous-record-type: named for the record function_made takes as result (Roc line 1104) *)
{ state : state; op : Bytecode.op }

type name_read_argument = 
(* port-suspect 2 anonymous-record-type: named for the record name_read takes as argument (Roc line 1386) *)
{ name : Rstr.t; slot : Ast.slot; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1386) *)
at : Lexer.source_position }

type name_write_argument = 
(* port-suspect 2 anonymous-record-type: named for the record name_write takes as argument (Roc line 1414) *)
{ name : Rstr.t; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1414) *)
at : Lexer.source_position }

type write_refusal_error = 
(* port-suspect 2 anonymous-union-type: named for the union write_refusal takes as error (Roc line 1449) *)
Writable

type update_compiled_argument = 
(* port-suspect 2 anonymous-record-type: named for the record update_compiled takes as argument (Roc line 1593) *)
{ target : Ast.target; update : Bytecode.update }

type call_compiled_argument = 
(* port-suspect 2 anonymous-record-type: named for the record call_compiled takes as argument (Roc line 1628) *)
{ callee : Ast.expression; arguments : Ast.element list; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1628) *)
at : Lexer.source_position }

type chain_call_argument = 
(* port-suspect 2 anonymous-record-type: named for the record chain_call takes as argument (Roc line 1744) *)
{ callee : Ast.expression; arguments : Ast.element list; optional : bool; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1744) *)
at : Lexer.source_position }

type exit_target_found_not_found = 
(* port-suspect 2 anonymous-union-type: named for the union exit_target builds (Roc line 433) *)
int option

type for_loop_always_tested = 
(* port-suspect 2 anonymous-union-type: named for the union for_loop builds (Roc line 709) *)
compiled option

type for_loop_not_boxed = 
(* port-suspect 2 anonymous-union-type: named for the union for_loop builds (Roc line 727) *)
Not_boxed

type try_compiled_caught_uncaught = 
(* port-suspect 2 anonymous-union-type: named for the union try_compiled builds (Roc line 828) *)
Caught of compiled | Uncaught

type switch_compiled_default_tested = 
(* port-suspect 2 anonymous-union-type: named for the union switch_compiled builds (Roc line 941) *)
Emitted_ops.t option

type switch_compiled_default_at_no_default = 
(* port-suspect 2 anonymous-union-type: named for the union switch_compiled builds (Roc line 970) *)
int option

type function_made_arguments_ops_state = 
(* port-suspect 2 anonymous-record-type: named for the record function_made builds (Roc line 1123) *)
{ arguments : Bytecode.arguments; ops : Emitted_ops.t; state : state }

exception Fault of program_error

(* A result's value, or its Err raised as Fault. *)
let or_fault = function Ok value -> value | Error error -> raise (Fault error)

let compiled (state : state) (ops : Emitted_ops.t) : compiled =
({ state = state; ops = ops } : compiled)

let rec capture_slot (state : state) ~level:(level) ~scope:(scope) ~index:(index) : with_hidden_slots_result =
begin
let declared = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 360) *)
(match (Rlist.get ((state : state).scopes) (scope)) with Ok value -> value | Error _ -> (Crash.crash "Compile.capture_slot: a scope the compiler has")) in
(if (U64.is_eq ((declared : scope).level) (level)) then (begin
(match (Rlist.get ((declared).places) (index)) with
| Ok (Bytecode.Boxed (slot)) -> (({ state = state; slot = slot } : with_hidden_slots_result))
| _ -> ((Crash.crash "Compile.capture_slot: a scope with a function literal inside boxes its variables")))
end)
else (begin

(* port-suspect 1 keyword-rename: function is an OCaml keyword (Roc line 367) *)
let function_ = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 367) *)
(match (Rlist.get ((state).functions) (level)) with Ok value -> value | Error _ -> (Crash.crash "Compile.capture_slot: a function being compiled")) in
(match (Rlist.find_first ((function_).captures) ((fun c ->
(((U64.is_eq ((c : capture).scope) (scope))) && ((U64.is_eq ((c : capture).index) (index))))))) with
| Ok (found) -> (({ state = state; slot = (found : capture).slot } : with_hidden_slots_result))
| Error (No_match) -> (begin
let ({ state = outer; slot = 
(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 371) *)
from; _ } : with_hidden_slots_result) = (capture_slot (state) ~level:(
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 371) *)
(U64.minus (level) (1))) ~scope:(scope) ~index:(index)) in
let known = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 372) *)
(match (Rlist.get ((outer).functions) (level)) with Ok value -> value | Error _ -> (Crash.crash "Compile.capture_slot: a function being compiled")) in
let slot = (known).slots in
let capture = ({ scope = scope; index = index; slot = slot; from = from } : capture) in
let grown = ({ (known) with slots = (U64.plus (slot) (1)); captures = (Rlist.append ((known).captures) (capture)); entry = (Rlist.append ((known).entry) ((Bytecode.Captured_box { slot = slot; capture = (Rlist.len ((known).captures)) }))) } : function_) in
({ state = ({ (outer) with functions = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 382) *)
(match (Rlist.set ((outer).functions) (level) (grown)) with Ok value -> value | Error _ -> (Crash.crash "Compile.capture_slot: a function being compiled")) } : state); slot = slot } : with_hidden_slots_result)
end))
end))
end

let reached_of (state : state) (slot : Ast.slot) : reached_of_result =
(match slot with
| Ast.Local { hops = hops; index = index; _ } -> (begin

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 337) *)
let at = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 337) *)
(U64.minus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 337) *)
(U64.minus ((Rlist.len ((state : state).scopes))) (1))) (hops)) in
let scope = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 338) *)
(match (Rlist.get ((state : state).scopes) (at)) with Ok value -> value | Error _ -> (Crash.crash "Compile.reached_of: Resolve counts no more scopes out than there are")) in
let place = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 339) *)
(match (Rlist.get ((scope).places) (index)) with Ok value -> value | Error _ -> (Crash.crash "Compile.reached_of: a variable its scope's layout names")) in
let kind = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 340) *)
(match (Rlist.get ((scope : scope).kinds) (index)) with Ok value -> value | Error _ -> (Crash.crash "Compile.reached_of: a variable its scope's layout names")) in
let level = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 341) *)
(U64.minus ((Rlist.len ((state).functions))) (1)) in
(if (U64.is_eq ((scope : scope).level) (level)) then (begin
let ready = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 343) *)
(match (Rlist.get ((scope).ready) (index)) with Ok value -> value | Error _ -> (Crash.crash "Compile.reached_of: a variable its scope's layout names")) in
({ state = state; reached = (Own { place = place; kind = kind; ready = ready }) } : reached_of_result)
end)
else (begin
let ({ state = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 346) *)
after; slot = box; _ } : with_hidden_slots_result) = (capture_slot (state) ~level:(level) ~scope:(at) ~index:(index)) in
({ state = after; reached = (Captured { slot = box; kind = kind }) } : reached_of_result)
end))
end)
| Ast.Global (index) -> (({ state = state; reached = Builtin (index) } : reached_of_result))
| Ast.Undeclared -> (({ state = state; reached = Undeclared } : reached_of_result))
| Ast.Unresolved -> ((Crash.crash "Compile.reached_of: Parser.program_of resolves every name")))

let declaration_ops (state : state) (slot : Ast.slot) : compiled =
begin
let ({ state = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 530) *)
after; reached = reached; _ } : reached_of_result) = (reached_of (state) (slot)) in
let op = (match reached with
| Own { place = Bytecode.Slot (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 532) *)
at); kind = _; ready = _; _ } -> (Bytecode.Set_local (at))
| Own { place = Bytecode.Boxed (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 533) *)
at); kind = _; ready = _; _ } -> (Bytecode.Set_boxed (at))
| _ -> ((Crash.crash "Compile.declaration_ops: Resolve places a declaration in its own scope"))) in
({ state = after; ops = (Emitted_ops.of_list [ Do (op) ]) } : compiled)
end

let with_function (state : state) (change : (function_ -> function_)) : state =
begin
let level = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 248) *)
(U64.minus ((Rlist.len ((state).functions))) (1)) in
({ (state) with functions = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 251) *)
(match (Rlist.update ((state).functions) (level) (change)) with Ok value -> value | Error _ -> (Crash.crash "Compile.with_function: a function is being compiled")) } : state)
end

(* port-suspect 4 long-function: 43 lines (Roc line 258) *)
let entered_scope (state : state) (layout : layout) : compiled =
begin

(* port-suspect 1 keyword-rename: function is an OCaml keyword (Roc line 259) *)
let function_ = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 259) *)
(match (Rlist.last ((state).functions)) with Ok value -> value | Error _ -> (Crash.crash "Compile.entered_scope: a function is being compiled")) in
let first = (function_).slots in
let count = (Rlist.len ((layout).names)) in
let boxed = (layout).capture in
let slots = (Rlist.from_iter ((U64.until (first) ((U64.plus (first) (count)))))) in
let places = (Rlist.map (slots) ((fun slot ->
(if boxed then (begin
Bytecode.Boxed (slot)
end)
else (begin
Bytecode.Slot (slot)
end))))) in
let entries = (if ((boxed) && ((((layout).boxes) = (At_call)))) then (begin
(Rlist.map_with_index (slots) ((fun slot index ->
(if (U64.is_lt (index) ((layout).parameters)) then (begin
Bytecode.Filled_box (slot)
end)
else (begin
Bytecode.Fresh_box (slot)
end)))))
end)
else (begin
Rlist.empty
end)) in
let ops = (if ((boxed) && ((((layout).boxes) = (At_entry)))) then (begin
(Rlist.fold_left (fun ops slot -> Emitted_ops.append ops (Do (Bytecode.New_box (slot)))) Emitted_ops.empty slots)
end)
else (begin
Emitted_ops.empty
end)) in
let grown = (with_function (state) ((fun f ->
({ (f) with slots = (U64.plus ((f).slots) (count)); entry = (Rlist.concat ((f).entry) (entries)) } : function_)))) in
let scope = (let evaluated_1 = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 294) *)
(U64.minus ((Rlist.len ((grown).functions))) (1)) in
let evaluated_4 = (Rlist.map ((Rlist.from_iter ((U64.until (0) (count))))) ((fun index ->
(U64.is_lt (index) ((layout).parameters))))) in
({ level = evaluated_1; places = places; kinds = (layout : layout).kinds; ready = evaluated_4 } : scope)) in
({ state = ({ (grown) with scopes = (Rlist.append ((grown : state).scopes) (scope)) } : state); ops = ops } : compiled)
end

let finished_code (state : state) ~ops:(ops) ~arguments:(arguments) ~form:(form) : Bytecode.code =
begin

(* port-suspect 1 keyword-rename: function is an OCaml keyword (Roc line 207) *)
let function_ = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 207) *)
(match (Rlist.last ((state).functions)) with Ok value -> value | Error _ -> (Crash.crash "Compile.finished_code: a function is being compiled")) in
({ ops = Rlist.to_array (Emitted_ops.finished (ops)); frame_size = (function_).slots; arguments = arguments; entry = Rlist.to_array (function_).entry; form = form; declarations = (function_).declarations } : Bytecode.code)
end

let kind_of_binding (binding : Ast.binding) : Bytecode.kind =
(match binding with
| Ast.Let -> (Bytecode.Mutable)
| Ast.Const -> (Bytecode.Fixed)
| Ast.Self_name -> (Bytecode.Self_name))

let kinds_of (names : Rstr.t Rlist.t) (statements : Ast.statement list) : Bytecode.kind Rlist.t =
begin
let kinds' = ref ((Rdict.empty)) in
List.iter (fun statement ->
begin
(match statement with
| Ast.Declare (binding, declarators) when ((binding) <> (Ast.Let)) -> (begin
List.iter (fun (declarator : Ast.declarator) ->
begin
List.iter (fun name ->
begin
kinds' := (Rdict.insert (!kinds') (name) ((kind_of_binding (binding))));
()
end) (Ast.pattern_names declarator.pattern);
()
end) declarators;
()
end)
| _ -> (()))
end) statements;
let kinds = !kinds' in
(Rlist.map (names) ((fun name ->

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 236) *)
(match (Rdict.get (kinds) (name)) with Ok value -> value | Error _ -> Bytecode.Mutable))))
end

let no_function_yet : function_ = ({ slots = 0; captures = Rlist.empty; entry = Rlist.empty; declarations = Rlist.empty } : function_)

let is_plain_local (reached : reached) : bool =
(match reached with
| Own { place = Bytecode.Slot (_); kind = Bytecode.Mutable; ready = true; _ } -> (true)
| _ -> (false))

let rec is_pure (expression : Ast.expression) : bool =
(match expression with
| Ast.Number (_, _, _) -> (true)
| Ast.Text (_) -> (true)
| Ast.Boolean (_) -> (true)
| Ast.Null -> (true)
| Ast.Undefined -> (true)
| Ast.Name (_, _, _) -> (true)
| Ast.Template (_, parts, _) -> ((List.for_all is_pure parts))
| Ast.Array_lit (items, _) -> ((List.for_all is_pure_element items))
| Ast.Object_lit (parts, _) -> ((List.for_all (fun part ->
(match part with
| Ast.Field (p) -> ((is_pure ((p : Ast.property).value)))
| Ast.Object_spread (spread, _) -> ((is_pure (spread))))) parts))
| Ast.Unary { operand = left; _ } -> ((is_pure (left)))
| Ast.Binary { left; right; _ } -> ((((is_pure (left))) && ((is_pure (right)))))
| Ast.Logical (_, left, right) -> ((((is_pure (left))) && ((is_pure (right)))))
| Ast.Conditional (test, yes, no) -> ((((is_pure (test))) && ((((is_pure (yes))) && ((is_pure (no)))))))
| Ast.Member { receiver = left; _ } -> ((is_pure (left)))
| Ast.Index { receiver = left; key = right; _ } -> ((((is_pure (left))) && ((is_pure (right)))))
| Ast.Assign _ -> (false)
| Ast.Update _ -> (false)
| Ast.Call _ -> (false)
| Ast.Function (_) -> (false)
| Ast.Destructure (_, _, _) -> (false)
| Ast.New (_, _, _) -> (false)
| Ast.Instance (_, _) -> (false)
| Ast.Instance_of (_, _, _, _) -> (false)
| Ast.Optional_member { receiver = left; _ } -> ((is_pure (left)))
| Ast.Optional_index { receiver = left; key = right; _ } -> ((((is_pure (left))) && ((is_pure (right)))))
| Ast.Optional_call _ -> (false)
| Ast.Chain (chain) -> ((is_pure (chain))))

and is_pure_element (element : Ast.element) : bool =
(match element with
| Ast.Single (expression) -> ((is_pure (expression)))
| Ast.Spread (expression, _) -> ((is_pure (expression))))

let name_peek (reached : reached) : Bytecode.op =
(match reached with
| Own { place = _; kind = _; ready = false; _ } -> (Bytecode.Push_undefined)
| Own { place = Bytecode.Slot (local); kind = _; ready = true; _ } -> (Bytecode.Load_local (local))
| Own { place = Bytecode.Boxed (box); kind = _; ready = true; _ } -> (Bytecode.Peek_boxed (box))
| Captured { slot = box; kind = _; _ } -> (Bytecode.Peek_boxed (box))
| Builtin (index) -> (Bytecode.Load_builtin (index))
| Undeclared -> ((Crash.crash "Compile.name_peek: an assignment to an undeclared name is refused before it reads")))

let name_read (state : state) ~name:(name) ~slot:(slot) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1387) *)
at) : compiled =
begin
let ({ state = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1388) *)
after; reached = reached; _ } : reached_of_result) = (reached_of (state) (slot)) in
let op = (match reached with
| Own { place = _; kind = _; ready = false; _ } -> ((Bytecode.Throw_unready { name = name; at = at }))
| Own { place = Bytecode.Slot (local); kind = _; ready = true; _ } -> (Bytecode.Load_local (local))
| Own { place = Bytecode.Boxed (box); kind = _; ready = true; _ } -> ((Bytecode.Load_boxed { slot = box; name = name; at = at }))
| Captured { slot = box; kind = _; _ } -> ((Bytecode.Load_boxed { slot = box; name = name; at = at }))
| Builtin (index) -> (Bytecode.Load_builtin (index))
| Undeclared -> ((Bytecode.Missing_name { name = name; at = at }))) in
(compiled (after) ((Emitted_ops.of_list [ Do (op) ])))
end

let name_write (reached : reached) ~name:(name) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1415) *)
at) : Bytecode.op =
(match reached with
| Own { place = _; kind = _; ready = false; _ } -> ((Bytecode.Throw_unready { name = name; at = at }))
| Own { kind = Bytecode.Self_name; _ } -> ((Crash.crash "Compile.name_write: write_refusal refuses it first"))
| Captured { kind = Bytecode.Self_name; _ } -> ((Crash.crash "Compile.name_write: write_refusal refuses it first"))
| Own { place = _; kind = Bytecode.Fixed; ready = true; _ } -> (Bytecode.Throw_constant (at))
| Own { place = Bytecode.Slot (local); kind = Bytecode.Mutable; ready = true; _ } -> (Bytecode.Store_local (local))
| Own { place = Bytecode.Boxed (box); kind = Bytecode.Mutable; ready = true; _ } -> ((Bytecode.Store_boxed { slot = box; name = name; kind = Bytecode.Mutable; at = at }))
| Captured { slot = box; kind = kind; _ } -> ((Bytecode.Store_boxed { slot = box; name = name; kind = kind; at = at }))
| Builtin (_) -> (Bytecode.Throw_constant (at))
| Undeclared -> ((Crash.crash "Compile.name_write: an assignment to an undeclared name is refused before it writes")))

let plain_slot (reached : reached) : int =
(match reached with
| Own { place = Bytecode.Slot (local); kind = _; ready = _; _ } -> (local)
| _ -> ((Crash.crash "Compile.plain_slot: asked only of a plain local")))

let skip_for (operator : Ast.logical_operator) (count : int) : Bytecode.op =
(match operator with
| Ast.And -> (Bytecode.Skip_if_falsy (count))
| Ast.Or -> (Bytecode.Skip_if_truthy (count))
| Ast.Nullish -> (Bytecode.Skip_if_defined (count)))

let self_name_refusal (name : Rstr.t) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1442) *)
at : Lexer.source_position) : Bytecode.op =
begin
let why = "a function expression's own name, which node ignores" in
Bytecode.Refuse (("unsupported: assigning to `" ^ (name) ^ "`, " ^ (why) ^ ((Value_rules.line_note (at)))))
end

let undeclared_refusal (name : Rstr.t) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1459) *)
at : Lexer.source_position) : Bytecode.op =
Bytecode.Refuse (("unsupported: assigning to `" ^ (name) ^ "`, which is not declared" ^ ((Value_rules.line_note (at)))))

let write_refusal (reached : reached) ~name:(name) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1450) *)
at) : Bytecode.op option =
(match reached with
| Undeclared -> (Some ((undeclared_refusal (name) (at))))
| Own { kind = Bytecode.Self_name; _ } -> (Some ((self_name_refusal (name) (at))))
| Captured { kind = Bytecode.Self_name; _ } -> (Some ((self_name_refusal (name) (at))))
| _ -> (None))

let is_spread (element : Ast.element) : bool =
(match element with
| Ast.Spread (_, _) -> (true)
| Ast.Single (_) -> (false))

let is_undeclared (state : state) (slot : Ast.slot) : bool =
(match ((reached_of (state) (slot))).reached with
| Undeclared -> (true)
| _ -> (false))

let is_undeclared_outside_node (state : state) (tree : Ast.expression) : bool =
(match tree with
| Ast.Name (name, slot, _) -> (begin
let undeclared = ((((reached_of (state) (slot))).reached) = (Undeclared)) in
((undeclared) && ((not ((Node_globals.is_node_global (name))))))
end)
| _ -> (false))

let is_optional_link (tree : Ast.expression) : bool =
(match tree with
| (Ast.Optional_member _ | Ast.Optional_index _ | Ast.Optional_call _) -> (true)
| _ -> (false))

let short_if_optional (tree : Ast.expression) : Emitted_ops.t =
(if (is_optional_link (tree)) then (begin
(Emitted_ops.of_list [ Short ])
end)
else (begin
Emitted_ops.empty
end))

let ops_of (ops : Bytecode.op Rlist.t) : Emitted_ops.t =
(Rlist.fold_left (fun emitted op -> Emitted_ops.append emitted (Do (op))) Emitted_ops.empty ops)

let name_declared (state : state) ~slot:(slot) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 514) *)
at) : compiled =
begin
let declared = (declaration_ops (state) (slot)) in
let kept = (match (Emitted_ops.first_items (declared : compiled).ops 2) with
| ([Do (Bytecode.Set_local (index))] | [Do (Bytecode.Set_boxed (index))]) -> ((with_function ((declared : compiled).state) ((fun made ->
({ (made) with declarations = (Rlist.append ((made).declarations) (({ slot = index; at = at } : Bytecode.declaration))) } : function_)))))
| _ -> ((declared : compiled).state)) in
({ (declared) with state = kept } : compiled)
end

let own_index (slot : Ast.slot) : int =
(match slot with
| Ast.Local { hops = 0; index = index; _ } -> (index)
| _ -> ((Crash.crash "Compile.own_index: Resolve places a declaration in its own scope")))

let with_ready (state : state) (slot : Ast.slot) : state =
begin
let index = (own_index (slot)) in
let last = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 317) *)
(U64.minus ((Rlist.len ((state : state).scopes))) (1)) in
({ (state) with scopes = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 320) *)
(match (Rlist.update ((state : state).scopes) (last) ((fun scope ->
({ (scope) with ready = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 322) *)
(match (Rlist.set ((scope).ready) (index) (true)) with Ok value -> value | Error _ -> (Crash.crash "Compile.with_ready: a variable its scope's layout names")) } : scope)))) with Ok value -> value | Error _ -> (Crash.crash "Compile.with_ready: a scope is open")) } : state)
end

let with_hidden_slots (state : state) (count : int) : with_hidden_slots_result =
begin

(* port-suspect 1 keyword-rename: function is an OCaml keyword (Roc line 308) *)
let function_ = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 308) *)
(match (Rlist.last ((state).functions)) with Ok value -> value | Error _ -> (Crash.crash "Compile.with_hidden_slots: a function is being compiled")) in
({ state = (with_function (state) ((fun f ->
({ (f) with slots = (U64.plus ((f).slots) (count)) } : function_)))); slot = (function_).slots } : with_hidden_slots_result)
end

let refusal (what : Rstr.t) : 'a =
(raise (Fault (Unsupported (("unsupported (vm): " ^ (what))))))

let left_scope (state : state) : state =
({ (state) with scopes = (Rlist.drop_last ((state : state).scopes) (1)) } : state)

let breakable_entered (state : state) ~kind:(kind) ~labels:(labels) : breakable_entered_result =
begin
let target = (Rlist.len ((state).breakables)) in
let breakable = ({ kind = kind; labels = labels; tries = (Rlist.len ((state : state).tries)) } : breakable) in
({ state = ({ (state) with breakables = (Rlist.append ((state).breakables) (breakable)) } : state); target = target } : breakable_entered_result)
end

let breakable_left (state : state) : state =
({ (state) with breakables = (Rlist.drop_last ((state).breakables) (1)) } : state)

let exit_target (state : state) ~leaving:(leaving) ~label:(label) : int =
begin
(* The innermost breakable that fits: the walk goes outward from the
   innermost and stops at the first fit, so a plain break costs one look
   however deep the loops nest. *)
let found = ref (None) in
let place' = ref ((Rlist.len ((state).breakables)) - 1) in
while !found = None && !place' >= 0 do
let breakable = (match (Rlist.get ((state).breakables) (!place')) with Ok value -> value | Error _ -> (Crash.crash "Compile.exit_target: a breakable the compiler has")) in
let fits = (match (leaving, label) with
| (Breaking, None) -> ((((breakable : breakable).kind) <> (Labelled)))
| (Continuing, None) -> ((((breakable : breakable).kind) = (Loop)))
| (Breaking, Some (name)) -> ((Rlist.contains ~eq:U64.is_eq ((breakable : breakable).labels) (name)))
| (Continuing, Some (name)) -> ((((((breakable : breakable).kind) = (Loop))) && ((Rlist.contains ~eq:U64.is_eq ((breakable : breakable).labels) (name)))))) in
(if fits then (begin
found := Some (!place')
end));
place' := ((!place') - (1))
done;
(match !found with
| Some (place) -> (place)
| None -> ((Crash.crash "Compile.exit_target: Parser.statement refuses a break or a continue with nothing to leave")))
end

(* The breakable at [target] closed over [ops]: Emitted_ops resolves its
   breaks and continues when the function is finished. *)
let resolved (ops : Emitted_ops.t) ~offset:(offset) ~exit:(exit) ~next:(next) ~target:(target) : Emitted_ops.t =
(Emitted_ops.resolved_breakable ops ~offset ~exit ~next ~target)

let rec block_body (state : state) (statements : Ast.statement list) : compiled =
begin
let hoisted = (hoisted_functions (state) (statements)) in
let body = (statement_list ((hoisted : compiled).state) (statements)) in
(compiled ((body : compiled).state) ((Emitted_ops.concat ((hoisted : compiled).ops) ((body : compiled).ops))))
end

and hoisted_functions (state : state) (statements : Ast.statement list) : compiled =
begin
let state' = ref (state) in
let ops = ref (Emitted_ops.empty) in
List.iter (fun statement ->
begin
(match statement with
| Ast.Function_declaration { definition; slot } -> (begin
(* A declaration's name is required; the closure holds it as an
   expression's would, named. *)
let made = (function_made (!state') ({ definition with Ast.name = Some definition.name })) in
let declared = (declaration_ops ((made : function_made_result).state) (slot)) in
state' := (with_ready ((declared : compiled).state) (slot));
ops := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 503) *)
(Emitted_ops.concat (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 503) *)
(Emitted_ops.append (!ops) (Do ((made).op)))) ((declared : compiled).ops));
()
end)
| _ -> (()))
end) statements;
(compiled (!state') (!ops))
end

(* port-suspect 4 long-function: 47 lines (Roc line 1105) *)
and function_made (state : state) (definition : Ast.function_definition) : function_made_result =
begin
let ready = (match definition.parameters.binding with
| Ast.Plain -> ((List.length (definition.parameters.names)))
| Ast.Patterned (_) -> (0)) in
let inner = ({ (state) with functions = (Rlist.append ((state).functions) (no_function_yet)); breakables = Rlist.empty; tries = Rlist.empty } : state) in
let names = Rlist.of_list definition.locals in
let entered = (entered_scope (inner) (({ names = names; kinds = (kinds_of (names) (definition.statements)); parameters = ready; capture = definition.captures; boxes = At_call } : layout))) in
let taken = (match definition.parameters.binding with
| Ast.Plain -> (({ state = (entered : compiled).state; ops = Emitted_ops.empty; arguments = Bytecode.Each (ready) } : function_made_arguments_ops_state))
| Ast.Patterned { items; rest } -> (begin
let ({ state = placed; slot = packed; _ } : with_hidden_slots_result) = (with_hidden_slots ((entered : compiled).state) (1)) in
let bound = (parameters_bound (placed) ~items:(items) ~rest:(rest) ~packed:(packed) ~at:(definition.position)) in
({ state = (bound : compiled).state; ops = (bound : compiled).ops; arguments = Bytecode.Packed (packed) } : function_made_arguments_ops_state)
end)) in
let body = (block_body ((taken : function_made_arguments_ops_state).state) (definition.statements)) in

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 1131) *)
let done_ = (body : compiled).state in
let code = (finished_code (done_) ~ops:((Emitted_ops.append ((Emitted_ops.append ((Emitted_ops.concat ((taken : function_made_arguments_ops_state).ops) ((body : compiled).ops))) (Do (Bytecode.Push_undefined)))) (Do (Bytecode.Return)))) ~arguments:((taken : function_made_arguments_ops_state).arguments) ~form:(definition.form)) in

(* port-suspect 1 keyword-rename: function is an OCaml keyword (Roc line 1140) *)
let function_ = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1140) *)
(match (Rlist.last ((done_).functions)) with Ok value -> value | Error _ -> (Crash.crash "Compile.function_made: the function is being compiled")) in
({ state = (let evaluated_2 = (Rlist.drop_last ((done_).functions) (1)) in
let evaluated_3 = (Rlist.drop_last ((done_ : state).scopes) (1)) in
({ codes = (Rlist.append ((done_).codes) (code)); functions = evaluated_2; scopes = evaluated_3; breakables = (state).breakables; tries = (state : state).tries } : state)); op = (Bytecode.Make_closure { code = (Rlist.len ((done_).codes)); captures = (Rlist.map ((function_).captures) ((fun c ->
(c).from))); definition = definition }) } : function_made_result)
end

and parameters_bound (state : state) ~items:(items : Ast.defaulted_pattern list) ~rest:(rest : Ast.pattern option) ~packed:(packed) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1159) *)
at) : compiled =
begin
let state' = ref (state) in
let ops = ref (Emitted_ops.empty) in
let i = ref (0) in
List.iter (fun (item : Ast.defaulted_pattern) ->
begin
let given = (defaulted (!state') (item.default)) in
let bound = (pattern_bound ((given : compiled).state) (item.pattern) (({ how = Declaring; origin = Value_rules.Argument; at = at } : pattern_binding))) in
state' := (bound : compiled).state;
ops := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1167) *)
(Emitted_ops.concat (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1167) *)
(Emitted_ops.concat (!ops) ((ops_of ((Rlist.of_list [ Bytecode.Load_local (packed); Bytecode.Item_of (!i) ])))))) (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1167) *)
(Emitted_ops.concat ((given : compiled).ops) ((bound : compiled).ops))));
i := ((!i) + (1));
()
end) items;
(match rest with
| None -> ((compiled (!state') (!ops)))
| Some (inner) -> (begin
let bound = (pattern_bound (!state') (inner) (({ how = Declaring; origin = Value_rules.Nested; at = at } : pattern_binding))) in
(compiled ((bound : compiled).state) ((Emitted_ops.concat ((Emitted_ops.concat (!ops) ((ops_of ((Rlist.of_list [ Bytecode.Load_local (packed); Bytecode.Items_from (!i) ])))))) ((bound : compiled).ops))))
end))
end

and defaulted (state : state) (default : Ast.expression option) : compiled =
(match default with
| None -> ((compiled (state) (Emitted_ops.empty)))
| Some (tree) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 1066) *)
let done_ = (expression_compiled (state) (tree)) in
(compiled ((done_ : compiled).state) ((Emitted_ops.concat ((Emitted_ops.of_list [ Do (Bytecode.Skip_if_not_undefined ((Emitted_ops.len ((done_ : compiled).ops)))) ])) ((done_ : compiled).ops))))
end))

(* port-suspect 4 long-function: 150 lines (Roc line 1182) *)
and expression_compiled (state : state) (tree : Ast.expression) : compiled =
(match tree with
| Ast.Number (number, _, _) -> ((compiled (state) ((Emitted_ops.of_list [ Do (Bytecode.Push_number (number)) ]))))
| Ast.Text (text) -> ((compiled (state) ((Emitted_ops.of_list [ Do (Bytecode.Push_text (text)) ]))))
| Ast.Boolean (truth) -> ((compiled (state) ((Emitted_ops.of_list [ Do (Bytecode.Push_boolean (truth)) ]))))
| Ast.Null -> ((compiled (state) ((Emitted_ops.of_list [ Do (Bytecode.Push_null) ]))))
| Ast.Undefined -> ((compiled (state) ((Emitted_ops.of_list [ Do (Bytecode.Push_undefined) ]))))
| Ast.Template (texts, parts, places) -> (begin
(* One walk over the three lists together: each substitution, the text
   piece after it and its place. The parser gives a template one more text
   piece than substitutions and one place per substitution, so the two
   crashes below never fire; which of them would fire first, and whether
   before or after the substitution compiles, is therefore no behaviour. *)
let rec pieces state ops (parts : Ast.expression list) (texts : Rstr.t list) (places : Lexer.source_position list) : compiled =
(match (parts, texts, places) with
| ([], _, _) -> (compiled state ops)
| (part :: parts, piece :: texts, at :: places) -> (begin
let done_ = (expression_compiled (state) (part)) in
pieces (done_ : compiled).state (Emitted_ops.append ((Emitted_ops.concat (ops) ((done_ : compiled).ops))) (Do (Bytecode.Template_part (piece, at)))) parts texts places
end)
| (_ :: _, [], _) -> (Crash.crash "Compile.expression_compiled: a template has a text piece after each substitution")
| (_ :: _, _, []) -> (Crash.crash "Compile: a place a substitution")) in
(match texts with
| first :: after -> (pieces state (Emitted_ops.of_list [ Do (Bytecode.Push_text (first)) ]) parts after places)
| [] -> (Crash.crash "Compile.expression_compiled: a template has a text piece before its first substitution"))
end)
| Ast.Name (name, slot, site) -> ((name_read (state) ~name:(name) ~slot:(slot) ~at:(site)))
| Ast.Array_lit (items, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1205) *)
at) -> (begin
(if (List.exists is_spread items) then (begin
(elements_array (state) (items))
end)
else (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 1209) *)
let done_ = (singles (state) (items)) in
(compiled ((done_ : compiled).state) ((Emitted_ops.append ((done_ : compiled).ops) (Do ((Bytecode.Make_array { count = (List.length (items)); at = at }))))))
end))
end)
| Ast.Object_lit (parts, _) -> (begin
let state' = ref (state) in
let ops' = ref ((Emitted_ops.of_list [ Do (Bytecode.New_object) ])) in
List.iter (fun part ->
begin
(match part with
| Ast.Field (written) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 1219) *)
let done_ = (expression_compiled (!state') ((written : Ast.property).value)) in
state' := (done_ : compiled).state;
ops' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1221) *)
(Emitted_ops.append (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1221) *)
(Emitted_ops.concat (!ops') ((done_ : compiled).ops))) (Do (Bytecode.Set_field ((written : Ast.property).key))));
()
end)
| Ast.Object_spread (spread, site) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 1224) *)
let done_ = (expression_compiled (!state') (spread)) in
state' := (done_ : compiled).state;
ops' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1226) *)
(Emitted_ops.append (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1226) *)
(Emitted_ops.concat (!ops') ((done_ : compiled).ops))) (Do (Bytecode.Spread_fields (site))));
()
end))
end) parts;
(compiled (!state') (!ops'))
end)
| Ast.Unary { operator = Ast.Type_of; operand; position = site; _ } when (is_undeclared_outside_node (state) (operand)) -> ((compiled (state) ((ops_of ((Rlist.of_list [ Bytecode.Push_undefined; Bytecode.Unary (Ast.Type_of, site) ]))))))
| Ast.Unary { operator; operand; position = site; _ } -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 1239) *)
let done_ = (expression_compiled (state) (operand)) in
(compiled ((done_ : compiled).state) ((Emitted_ops.append ((done_ : compiled).ops) (Do (Bytecode.Unary (operator, site))))))
end)
| Ast.Binary { operator; left; right; position = site; _ } -> (begin
let first = (expression_compiled (state) (left)) in
let second = (expression_compiled ((first : compiled).state) (right)) in
(compiled ((second : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat ((first : compiled).ops) ((second : compiled).ops))) (Do (Bytecode.Binary (operator, site))))))
end)
| Ast.Logical (operator, left, right) -> (begin
let first = (expression_compiled (state) (left)) in
let second = (expression_compiled ((first : compiled).state) (right)) in
(compiled ((second : compiled).state) ((Emitted_ops.concat ((Emitted_ops.append ((first : compiled).ops) (Do ((skip_for (operator) ((Emitted_ops.len ((second : compiled).ops)))))))) ((second : compiled).ops))))
end)
| Ast.Conditional (test, yes, no) -> (begin
let tested = (expression_compiled (state) (test)) in

(* port-suspect 1 keyword-rename: then is an OCaml keyword (Roc line 1254) *)
let then_ = (expression_compiled ((tested : compiled).state) (yes)) in
let otherwise = (expression_compiled ((then_ : compiled).state) (no)) in
(compiled ((otherwise : compiled).state) ((Emitted_ops.concat ((Emitted_ops.concat ((Emitted_ops.append ((tested : compiled).ops) (Do (Bytecode.Jump_if_false ((U64.plus ((Emitted_ops.len ((then_ : compiled).ops))) (1))))))) ((Emitted_ops.append ((then_ : compiled).ops) (Do (Bytecode.Jump ((Emitted_ops.len ((otherwise : compiled).ops))))))))) ((otherwise : compiled).ops))))
end)
| Ast.Assign { target; operator; value; position = site; operator_position = _ } -> ((assignment (state) ~target:(target) ~operator:(operator) ~value:(value) ~at:(site)))
| Ast.Update { target; step; fixity; position = site; operator_position = _ } -> (begin
let update = ({ delta = (match step with
| Ast.Increment -> (1.0)
| Ast.Decrement -> (-1.0)); fixity = fixity; at = site } : Bytecode.update) in
(update_compiled (state) ~target:(target) ~update:(update))
end)
| Ast.Member { receiver = object_; key; position = site; _ } -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 1280) *)
let done_ = (expression_compiled (state) (object_)) in
(compiled ((done_ : compiled).state) ((Emitted_ops.append ((done_ : compiled).ops) (Do (Bytecode.Get_property (key, site))))))
end)
| Ast.Index { receiver = object_; key; position = site; _ } -> (begin
let first = (expression_compiled (state) (object_)) in
let second = (expression_compiled ((first : compiled).state) (key)) in
(compiled ((second : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat ((first : compiled).ops) ((second : compiled).ops))) (Do (Bytecode.Get_index (site))))))
end)
| Ast.Call { callee; arguments; position = site; _ } -> ((call_compiled (state) (({ callee = callee; arguments = arguments; at = site } : call_compiled_argument))))
| Ast.Function (definition) -> (begin
let made = (function_made (state) (definition)) in
(compiled ((made : function_made_result).state) ((Emitted_ops.of_list [ Do ((made).op) ])))
end)
(* `new Array(n)` is read only as `.fill`'s receiver (call_compiled), as
   kava reads it: alone, its items are holes, which the VM doesn't make. *)
| Ast.New ((Ast.Name ("Array", slot, _)), _, site) when ((match slot with Ast.Local _ -> false | _ -> true)) -> (begin
(refusal (("unsupported: `new Array(n)` but filled, `new Array(n).fill(v)`: its items are holes until filled" ^ ((Value_rules.line_note (site))))))
end)
| Ast.New (callee, arguments, site) -> ((new_compiled (state) (callee) (arguments) (site)))
| Ast.Instance (classes, methods) -> (begin
let table = (expression_compiled (state) (methods)) in
(compiled ((table : compiled).state) ((Emitted_ops.append ((table : compiled).ops) (Do (Bytecode.New_instance ((Rlist.of_list classes)))))))
end)
| Ast.Instance_of (value, 
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 1309) *)
class_, name, _) -> (begin
let first = (expression_compiled (state) (value)) in
let second = (expression_compiled ((first : compiled).state) (class_)) in
(compiled ((second : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat ((first : compiled).ops) ((second : compiled).ops))) (Do (Bytecode.Instance_of (name))))))
end)
| Ast.Chain (chain) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 1315) *)
let done_ = (link_compiled (state) (chain)) in
(* Each Short of the chain jumps to its end, resolved when the function
   is finished. *)
(compiled ((done_ : compiled).state) ((Emitted_ops.resolved_chain ((done_ : compiled).ops))))
end)
| (Ast.Optional_member _ | Ast.Optional_index _ | Ast.Optional_call _) -> ((Crash.crash "Compile.expression_compiled: Parser.call_or_member puts an optional link inside a Chain"))
| Ast.Destructure (pattern, value, site) -> (begin
let made = (expression_compiled (state) (value)) in
let bound = (pattern_bound ((made : compiled).state) (pattern) (({ how = Assigning; origin = Value_rules.Written (value); at = site } : pattern_binding))) in
(compiled ((bound : compiled).state) ((Emitted_ops.concat ((Emitted_ops.append ((made : compiled).ops) (Do (Bytecode.Duplicate)))) ((bound : compiled).ops))))
end))

(* port-suspect 4 long-function: 64 lines (Roc line 1469) *)
and assignment (state : state) ~target:(target) ~operator:(operator) ~value:(value) ~at:(site) : compiled =
(match target with
| Ast.To_name (name, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1471) *)
at) -> (begin
let ({ state = placed; reached = reached; _ } : reached_of_result) = (reached_of (state) (slot)) in
(match (write_refusal (reached) ~name:(name) ~at:(at)) with
| Some (refused) -> ((compiled (placed) ((Emitted_ops.of_list [ Do (refused) ]))))
| None -> (begin
let made = (expression_compiled (placed) (value)) in
let write = (name_write (reached) ~name:(name) ~at:(at)) in
let ops = (match operator with
| Ast.Set -> ((Emitted_ops.append ((made : compiled).ops) (Do (write))))
| Ast.Combine (Ast.Add) when (((is_pure (value))) && ((is_plain_local (reached)))) -> ((Emitted_ops.append ((made : compiled).ops) (Do ((Bytecode.Append_local { slot = (plain_slot (reached)); at = site })))))
| Ast.Combine (binary) -> ((Emitted_ops.append ((Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.of_list [ Do ((name_peek (reached))) ])) ((made : compiled).ops))) (Do (Bytecode.Binary (binary, site))))) (Do (write))))
| Ast.Logically (logical) -> (begin
let read = (name_read (placed) ~name:(name) ~slot:(slot) ~at:(at)) in
let rest = (Emitted_ops.append ((made : compiled).ops) (Do (write))) in
(Emitted_ops.concat ((Emitted_ops.append ((read : compiled).ops) (Do ((skip_for (logical) ((Emitted_ops.len (rest)))))))) (rest))
end)) in
(compiled ((made : compiled).state) (ops))
end))
end)
| Ast.To_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1492) *)
object_, key) -> (begin
let holder = (expression_compiled (state) (object_)) in
let made = (expression_compiled ((holder : compiled).state) (value)) in
let ops = (match operator with
| Ast.Set -> ((Emitted_ops.append ((Emitted_ops.concat ((holder : compiled).ops) ((made : compiled).ops))) (Do (Bytecode.Set_property (key, site)))))
| Ast.Combine (binary) -> ((Emitted_ops.append ((Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.append ((Emitted_ops.append ((holder : compiled).ops) (Do (Bytecode.Duplicate)))) (Do (Bytecode.Get_property (key, site))))) ((made : compiled).ops))) (Do (Bytecode.Binary (binary, site))))) (Do (Bytecode.Set_property (key, site)))))
| Ast.Logically (logical) -> (begin
let rest = (Emitted_ops.append ((Emitted_ops.append ((made : compiled).ops) (Do (Bytecode.Set_property (key, site))))) (Do (Bytecode.Jump (1)))) in
(Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.append ((Emitted_ops.append ((Emitted_ops.append ((holder : compiled).ops) (Do (Bytecode.Duplicate)))) (Do (Bytecode.Get_property (key, site))))) (Do ((skip_for (logical) ((Emitted_ops.len (rest)))))))) (rest))) (Do (Bytecode.Nip)))
end)) in
(compiled ((made : compiled).state) (ops))
end)
| Ast.To_index {
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1511) *)
receiver = object_; key; _ } -> (begin
let holder = (expression_compiled (state) (object_)) in
let keyed = (expression_compiled ((holder : compiled).state) (key)) in
let made = (expression_compiled ((keyed : compiled).state) (value)) in
let both = (Emitted_ops.concat ((holder : compiled).ops) ((keyed : compiled).ops)) in
let ops = (match operator with
| Ast.Set -> ((Emitted_ops.append ((Emitted_ops.concat (both) ((made : compiled).ops))) (Do (Bytecode.Set_index (site)))))
| Ast.Combine (binary) -> ((Emitted_ops.append ((Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.append ((Emitted_ops.append (both) (Do (Bytecode.Duplicate_pair)))) (Do (Bytecode.Get_index (site))))) ((made : compiled).ops))) (Do (Bytecode.Binary (binary, site))))) (Do (Bytecode.Set_index (site)))))
| Ast.Logically (logical) -> (begin
let rest = (Emitted_ops.append ((Emitted_ops.append ((made : compiled).ops) (Do (Bytecode.Set_index (site))))) (Do (Bytecode.Jump (2)))) in
(Emitted_ops.append ((Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.append ((Emitted_ops.append ((Emitted_ops.append (both) (Do (Bytecode.Duplicate_pair)))) (Do (Bytecode.Get_index (site))))) (Do ((skip_for (logical) ((Emitted_ops.len (rest)))))))) (rest))) (Do (Bytecode.Nip)))) (Do (Bytecode.Nip)))
end)) in
(compiled ((made : compiled).state) (ops))
end))

(* port-suspect 4 long-function: 72 lines (Roc line 1629) *)

(* port-suspect 2 record-as-named-arguments: 2 callers, not all literals; reads every field; suggested: call_compiled state ~callee ~arguments ~at (Roc line 1629) *)
and new_compiled (state : state) (callee : Ast.expression) (arguments : Ast.element list) (site : Lexer.source_position) : compiled =
(if (List.exists is_spread arguments) then (begin
(refusal (("spread in `new`'s arguments" ^ ((Value_rules.line_note (site))))))
end)
else (begin
let made = (expression_compiled (state) (callee)) in
let given = (singles ((made : compiled).state) (arguments)) in
(compiled ((given : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat ((made : compiled).ops) ((given : compiled).ops))) (Do ((Bytecode.Construct { count = (List.length (arguments)); callee = callee; at = site }))))))
end))

and call_compiled (state : state) (({ callee = callee; arguments = arguments; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1629) *)
at; _ } : call_compiled_argument) : call_compiled_argument) : compiled =
begin
let spreads = (List.exists is_spread arguments) in
(match callee with
| Ast.Member { receiver = object_; key = name; _ } -> (begin
let holder = (match object_ with
| Ast.New (made, made_arguments, made_at) when ((name = "fill")) -> ((new_compiled (state) (made) (made_arguments) (made_at)))
| _ -> ((expression_compiled (state) (object_)))) in
let given = (if spreads then (begin
(elements_array ((holder : compiled).state) (arguments))
end)
else (begin
(singles ((holder : compiled).state) (arguments))
end)) in
let call = (if spreads then (begin
(Bytecode.Call_method_spread { name = name; callee = callee; at = at })
end)
else (begin
(Bytecode.Call_method { name = name; site = ({ count = (List.length (arguments)); callee = callee; at = at } : Bytecode.call_site) })
end)) in
(compiled ((given : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.append ((holder : compiled).ops) (Do (Bytecode.Method_lookup (name, at))))) ((given : compiled).ops))) (Do (call)))))
end)
| Ast.Index { receiver = object_; key; position = key_at; _ } when (not (spreads)) -> (begin
let holder = (expression_compiled (state) (object_)) in
let keyed = (expression_compiled ((holder : compiled).state) (key)) in
let given = (singles ((keyed : compiled).state) (arguments)) in
let read = (Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.append ((holder : compiled).ops) (Do (Bytecode.Duplicate)))) ((keyed : compiled).ops))) (Do (Bytecode.Get_index (key_at)))) in
let site = ({ count = (List.length (arguments)); callee = callee; at = at } : Bytecode.call_site) in
(compiled ((given : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat (read) ((given : compiled).ops))) (Do (Bytecode.Call_indexed (site))))))
end)
| Ast.Name ("indexOfFrom", slot, name_at) when (((not (spreads))) && ((is_undeclared (state) (slot)))) -> ((match arguments with
| [Ast.Single (receiver); target; 
(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 1668) *)
from] -> (begin
(* The Member made here spans the `indexOfFrom` name it stands for. *)
let searched = ({ callee = Ast.Member { receiver; key = "indexOf"; position = name_at; span = { start_offset = name_at.offset; end_offset = name_at.offset + String.length "indexOfFrom" } }; arguments = [ target; from ]; at = at } : call_compiled_argument) in
(call_compiled (state) (searched))
end)
| _ -> (begin
let taken = "`indexOfFrom` takes exactly three arguments" in
(raise (Fault (Unsupported (("unsupported: " ^ (taken) ^ ((Value_rules.line_note (at))))))))
end)))
| Ast.Index _ -> (begin
let refused = "unsupported: a call by a computed key with a spread" in
(raise (Fault (Unsupported (((refused) ^ ((Value_rules.line_note (at))))))))
end)
| _ -> (begin

(* port-suspect 1 keyword-rename: function is an OCaml keyword (Roc line 1686) *)
let function_ = (expression_compiled (state) (callee)) in
let given = (if spreads then (begin
(elements_array ((function_ : compiled).state) (arguments))
end)
else (begin
(singles ((function_ : compiled).state) (arguments))
end)) in
let call = (if spreads then (begin
(Bytecode.Call_spread { callee = callee; at = at })
end)
else (begin
(Bytecode.Call { count = (List.length (arguments)); callee = callee; at = at })
end)) in
(compiled ((given : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat ((function_ : compiled).ops) ((given : compiled).ops))) (Do (call)))))
end))
end

and elements_array (state : state) (elements : Ast.element list) : compiled =
begin
let state' = ref (state) in
let ops = ref ((Emitted_ops.of_list [ Do (Bytecode.New_array) ])) in
List.iter (fun element ->
begin
(match element with
| Ast.Single (tree) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 1372) *)
let done_ = (expression_compiled (!state') (tree)) in
state' := (done_ : compiled).state;
ops := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1374) *)
(Emitted_ops.append (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1374) *)
(Emitted_ops.concat (!ops) ((done_ : compiled).ops))) (Do (Bytecode.Append_item)));
()
end)
| Ast.Spread (tree, site) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 1377) *)
let done_ = (expression_compiled (!state') (tree)) in
state' := (done_ : compiled).state;
ops := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1379) *)
(Emitted_ops.append (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1379) *)
(Emitted_ops.concat (!ops) ((done_ : compiled).ops))) (Do ((Bytecode.Append_spread { source = tree; at = site }))));
()
end))
end) elements;
(compiled (!state') (!ops))
end

and singles (state : state) (elements : Ast.element list) : compiled =
begin
let state' = ref (state) in
let ops = ref (Emitted_ops.empty) in
List.iter (fun element ->
begin
(match element with
| Ast.Single (tree) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 1354) *)
let done_ = (expression_compiled (!state') (tree)) in
state' := (done_ : compiled).state;
ops := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1356) *)
(Emitted_ops.concat (!ops) ((done_ : compiled).ops));
()
end)
| Ast.Spread (_, _) -> ((Crash.crash "Compile.singles: its callers pass elements without a spread")))
end) elements;
(compiled (!state') (!ops))
end

and link_compiled (state : state) (tree : Ast.expression) : compiled =
(match tree with
| (Ast.Member { receiver = object_; key; position = site; _ } | Ast.Optional_member { receiver = object_; key; position = site; _ }) -> (begin
let holder = (link_compiled (state) (object_)) in
(compiled ((holder : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat ((holder : compiled).ops) ((short_if_optional (tree))))) (Do (Bytecode.Get_property (key, site))))))
end)
| (Ast.Index { receiver = object_; key; position = site; _ } | Ast.Optional_index { receiver = object_; key; position = site; _ }) -> (begin
let holder = (link_compiled (state) (object_)) in
let keyed = (expression_compiled ((holder : compiled).state) (key)) in
(compiled ((keyed : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.concat ((holder : compiled).ops) ((short_if_optional (tree))))) ((keyed : compiled).ops))) (Do (Bytecode.Get_index (site))))))
end)
| (Ast.Call { callee; arguments; position = site; _ } | Ast.Optional_call { callee; arguments; position = site; _ }) -> ((chain_call (state) ~callee:(callee) ~arguments:(arguments) ~optional:((is_optional_link (tree))) ~at:(site)))
| _ -> ((expression_compiled (state) (tree))))

(* port-suspect 4 long-function: 45 lines (Roc line 1745) *)
and chain_call (state : state) ~callee:(callee) ~arguments:(arguments) ~optional:(optional) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1745) *)
at) : compiled =
begin
let spreads = (List.exists is_spread arguments) in
let plain_call = (if spreads then (begin
(Bytecode.Call_spread { callee = callee; at = at })
end)
else (begin
(Bytecode.Call { count = (List.length (arguments)); callee = callee; at = at })
end)) in
(match callee with
| (Ast.Member { receiver = object_; key = name; _ } | Ast.Optional_member { receiver = object_; key = name; _ }) -> (begin
let holder = (link_compiled (state) (object_)) in
let reached = (Emitted_ops.concat ((holder : compiled).ops) ((short_if_optional (callee)))) in
let given = (if spreads then (begin
(elements_array ((holder : compiled).state) (arguments))
end)
else (begin
(singles ((holder : compiled).state) (arguments))
end)) in
(if optional then (begin

(* port-suspect 1 keyword-rename: function is an OCaml keyword (Roc line 1763) *)
let function_ = (Emitted_ops.append ((Emitted_ops.append (reached) (Do (Bytecode.Get_property (name, at))))) (Short)) in
(compiled ((given : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat (function_) ((given : compiled).ops))) (Do (plain_call)))))
end)
else (begin
let call = (if spreads then (begin
(Bytecode.Call_method_spread { name = name; callee = callee; at = at })
end)
else (begin
(Bytecode.Call_method { name = name; site = ({ count = (List.length (arguments)); callee = callee; at = at } : Bytecode.call_site) })
end)) in
(compiled ((given : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.append (reached) (Do (Bytecode.Method_lookup (name, at))))) ((given : compiled).ops))) (Do (call)))))
end))
end)
| _ -> (begin

(* port-suspect 1 keyword-rename: function is an OCaml keyword (Roc line 1775) *)
let function_ = (link_compiled (state) (callee)) in
let given = (if spreads then (begin
(elements_array ((function_ : compiled).state) (arguments))
end)
else (begin
(singles ((function_ : compiled).state) (arguments))
end)) in
let short = (if optional then (begin
(Emitted_ops.of_list [ Short ])
end)
else (begin
Emitted_ops.empty
end)) in
(compiled ((given : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.concat ((function_ : compiled).ops) (short))) ((given : compiled).ops))) (Do (plain_call)))))
end))
end

(* port-suspect 4 long-function: 51 lines (Roc line 1006) *)
and pattern_bound (state : state) (pattern : Ast.pattern) (binding : pattern_binding) : compiled =
(match pattern with
| Ast.Leaf (target) -> ((leaf_bound (state) (target) (binding)))
| Ast.Array_pattern (items, rest) -> (begin
let ({ state = placed; slot = walked; _ } : with_hidden_slots_result) = (with_hidden_slots (state) (1)) in
let state' = ref (placed) in
let ops = ref ((ops_of ((Rlist.of_list [ (Bytecode.Destructure_items { origin = (binding).origin; at = (binding : pattern_binding).at }); Bytecode.Set_local (walked) ])))) in
let i = ref (0) in
List.iter (fun item ->
begin
(match item with
| Ast.Hole -> (())
| Ast.Item { pattern = inner; default } -> (begin
let given = (defaulted (!state') (default)) in
let bound = (pattern_bound ((given : compiled).state) (inner) (({ (binding) with origin = Value_rules.Nested } : pattern_binding))) in
state' := (bound : compiled).state;
ops := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1021) *)
(Emitted_ops.concat (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1021) *)
(Emitted_ops.concat (!ops) ((ops_of ((Rlist.of_list [ Bytecode.Load_local (walked); Bytecode.Item_of (!i) ])))))) (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1021) *)
(Emitted_ops.concat ((given : compiled).ops) ((bound : compiled).ops))));
()
end));
i := ((!i) + (1));
()
end) items;
(match rest with
| None -> ((compiled (!state') (!ops)))
| Some (inner) -> (begin
let bound = (pattern_bound (!state') (inner) (({ (binding) with origin = Value_rules.Nested } : pattern_binding))) in
(compiled ((bound : compiled).state) ((Emitted_ops.concat ((Emitted_ops.concat (!ops) ((ops_of ((Rlist.of_list [ Bytecode.Load_local (walked); Bytecode.Items_from (!i) ])))))) ((bound : compiled).ops))))
end))
end)
| Ast.Object_pattern (properties, rest) -> (begin
let ({ state = placed; slot = held; _ } : with_hidden_slots_result) = (with_hidden_slots (state) (1)) in
let state' = ref (placed) in
let ops = ref ((ops_of ((Rlist.of_list [ (Bytecode.Check_destructurable { properties = properties; origin = (binding).origin; at = (binding : pattern_binding).at }); Bytecode.Set_local (held) ])))) in
List.iter (fun (part : Ast.property_pattern) ->
begin
let given = (defaulted (!state') (part.value.default)) in
let bound = (pattern_bound ((given : compiled).state) (part.value.pattern) (({ (binding) with origin = Value_rules.Nested } : pattern_binding))) in
state' := (bound : compiled).state;
ops := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1045) *)
(Emitted_ops.concat (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1045) *)
(Emitted_ops.concat (!ops) ((ops_of ((Rlist.of_list [ Bytecode.Load_local (held); Bytecode.Get_property (part.key, (binding : pattern_binding).at) ])))))) (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1045) *)
(Emitted_ops.concat ((given : compiled).ops) ((bound : compiled).ops))));
()
end) properties;
(match rest with
| None -> ((compiled (!state') (!ops)))
| Some (inner) -> (begin
let bound = (pattern_bound (!state') (inner) (({ (binding) with origin = Value_rules.Nested } : pattern_binding))) in
let left = (Bytecode.Properties_left { keys = (Rlist.of_list (Long_lists.map (fun (part : Ast.property_pattern) -> part.key) properties)); at = (binding : pattern_binding).at }) in
(compiled ((bound : compiled).state) ((Emitted_ops.concat ((Emitted_ops.concat (!ops) ((ops_of ((Rlist.of_list [ Bytecode.Load_local (held); left ])))))) ((bound : compiled).ops))))
end))
end))

and leaf_bound (state : state) (target : Ast.target) (binding : pattern_binding) : compiled =
(match ((binding).how, target) with
| (Declaring, Ast.To_name (_, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1074) *)
at)) -> (begin
let declared = (name_declared (state) ~slot:(slot) ~at:(at)) in
(compiled ((with_ready ((declared : compiled).state) (slot))) ((declared : compiled).ops))
end)
| (Declaring, _) -> ((Crash.crash "Compile.leaf_bound: Parser.pattern declares names alone"))
| (Assigning, Ast.To_name (name, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1079) *)
at)) -> (begin
let ({ state = placed; reached = reached; _ } : reached_of_result) = (reached_of (state) (slot)) in
(match (write_refusal (reached) ~name:(name) ~at:(at)) with
| Some (refused) -> ((compiled (placed) ((Emitted_ops.of_list [ Do (refused) ]))))
| None -> (begin
let write = (name_write (reached) ~name:(name) ~at:(at)) in
(compiled (placed) ((ops_of ((Rlist.of_list [ write; Bytecode.Pop ])))))
end))
end)
| (Assigning, Ast.To_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1089) *)
object_, key)) -> (begin
let holder = (expression_compiled (state) (object_)) in
(compiled ((holder : compiled).state) ((Emitted_ops.concat ((holder : compiled).ops) ((ops_of ((Rlist.of_list [ Bytecode.Swap; Bytecode.Set_property (key, (binding : pattern_binding).at); Bytecode.Pop ])))))))
end)
| (Assigning, Ast.To_index {
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1093) *)
receiver = object_; key; _ }) -> (begin
let holder = (expression_compiled (state) (object_)) in
let keyed = (expression_compiled ((holder : compiled).state) (key)) in
(compiled ((keyed : compiled).state) ((Emitted_ops.concat ((Emitted_ops.concat ((holder : compiled).ops) ((keyed : compiled).ops))) ((ops_of ((Rlist.of_list [ Bytecode.Rotate; Bytecode.Set_index ((binding : pattern_binding).at); Bytecode.Pop ])))))))
end))

and update_compiled (state : state) ~target:(target) ~update:(update) : compiled =
(match target with
| Ast.To_name (name, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1596) *)
at) -> (begin
let ({ state = placed; reached = reached; _ } : reached_of_result) = (reached_of (state) (slot)) in
let ops = (match reached with
| Own { kind = Bytecode.Self_name; _ } -> ((Rlist.of_list [ (self_name_refusal (name) (at)) ]))
| Captured { kind = Bytecode.Self_name; _ } -> ((Rlist.of_list [ (self_name_refusal (name) (at)) ]))
| Own { place = _; kind = _; ready = false; _ } -> ((Rlist.of_list [ (Bytecode.Throw_unready { name = name; at = at }) ]))
| Own { place = Bytecode.Slot (local); kind = Bytecode.Mutable; ready = true; _ } -> ((Rlist.of_list [ (Bytecode.Update_local { slot = local; step = update }) ]))
| Own { place = Bytecode.Slot (local); kind = Bytecode.Fixed; ready = true; _ } -> ((Rlist.of_list [ Bytecode.Load_local (local); Bytecode.Update_fixed ((update : Bytecode.update).at) ]))
| Own { place = Bytecode.Boxed (box); kind = kind; ready = true; _ } -> ((Rlist.of_list [ (Bytecode.Update_boxed { slot = box; name = name; kind = kind; step = update }) ]))
| Captured { slot = box; kind = kind; _ } -> ((Rlist.of_list [ (Bytecode.Update_boxed { slot = box; name = name; kind = kind; step = update }) ]))
| Builtin (index) -> ((Rlist.of_list [ Bytecode.Load_builtin (index); Bytecode.Update_fixed ((update : Bytecode.update).at) ]))
| Undeclared -> ((Rlist.of_list [ (Bytecode.Missing_name { name = name; at = at }) ]))) in
(compiled (placed) ((ops_of (ops))))
end)
| Ast.To_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1611) *)
object_, key) -> (begin
let holder = (expression_compiled (state) (object_)) in
(compiled ((holder : compiled).state) ((Emitted_ops.append ((holder : compiled).ops) (Do ((Bytecode.Update_property { key = key; step = update }))))))
end)
| Ast.To_index {
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1615) *)
receiver = object_; key; _ } -> (begin
let holder = (expression_compiled (state) (object_)) in
let keyed = (expression_compiled ((holder : compiled).state) (key)) in
(compiled ((keyed : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat ((holder : compiled).ops) ((keyed : compiled).ops))) (Do (Bytecode.Update_index (update))))))
end))

and statement_list (state : state) (statements : Ast.statement list) : compiled =
begin
let state' = ref (state) in
let ops = ref (Emitted_ops.empty) in
List.iter (fun statement ->
begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 544) *)
let done_ = (statement_compiled (!state') (statement)) in
state' := (done_ : compiled).state;
ops := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 546) *)
(Emitted_ops.concat (!ops) ((done_ : compiled).ops));
()
end) statements;
(compiled (!state') (!ops))
end

(* port-suspect 4 long-function: 50 lines (Roc line 552) *)
and statement_compiled (state : state) (statement : Ast.statement) : compiled =
(match statement with
| Ast.Expression (tree) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 555) *)
let done_ = (expression_compiled (state) (tree)) in
(compiled ((done_ : compiled).state) ((Emitted_ops.append ((done_ : compiled).ops) (Do (Bytecode.Pop)))))
end)
| Ast.Declare (_, declarators) -> ((declarations (state) (declarators)))
| Ast.Function_declaration _ -> ((compiled (state) (Emitted_ops.empty)))
| Ast.If (test, yes, no) -> (begin
let tested = (expression_compiled (state) (test)) in

(* port-suspect 1 keyword-rename: then is an OCaml keyword (Roc line 562) *)
let then_ = (statement_compiled ((tested : compiled).state) (yes)) in
let otherwise = (statement_compiled ((then_ : compiled).state) (no)) in
let ops = (if (Emitted_ops.is_empty ((otherwise : compiled).ops)) then (begin
(Emitted_ops.concat ((Emitted_ops.append ((tested : compiled).ops) (Do (Bytecode.Jump_if_false ((Emitted_ops.len ((then_ : compiled).ops))))))) ((then_ : compiled).ops))
end)
else (begin
(Emitted_ops.concat ((Emitted_ops.concat ((Emitted_ops.append ((tested : compiled).ops) (Do (Bytecode.Jump_if_false ((U64.plus ((Emitted_ops.len ((then_ : compiled).ops))) (1))))))) ((Emitted_ops.append ((then_ : compiled).ops) (Do (Bytecode.Jump ((Emitted_ops.len ((otherwise : compiled).ops))))))))) ((otherwise : compiled).ops))
end)) in
(compiled ((otherwise : compiled).state) (ops))
end)
| Ast.While (loop) -> ((while_loop (state) (loop)))
| Ast.For (loop) -> ((for_loop (state) (loop)))
| Ast.For_of (loop) -> ((for_of_loop (state) (loop)))
| Ast.Block_statement (tree_block) -> ((block (state) (tree_block)))
| Ast.Return (tree) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 582) *)
let done_ = (expression_compiled (state) (tree)) in
let leaving = (tries_left ((done_ : compiled).state) (0)) in
(compiled ((leaving : compiled).state) ((Emitted_ops.append ((Emitted_ops.concat ((done_ : compiled).ops) ((leaving : compiled).ops))) (Do (Bytecode.Return)))))
end)
| Ast.Throw (tree, site) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 587) *)
let done_ = (expression_compiled (state) (tree)) in
(compiled ((done_ : compiled).state) ((Emitted_ops.append ((done_ : compiled).ops) (Do (Bytecode.Throw (site))))))
end)
| Ast.Try (tree) -> ((try_compiled (state) (tree)))
| Ast.Switch (tree) -> ((switch_compiled (state) (tree)))
| Ast.Break (label) -> ((exit_compiled (state) ~leaving:(Breaking) ~label:(label)))
| Ast.Continue (label) -> ((exit_compiled (state) ~leaving:(Continuing) ~label:(label)))
| Ast.Labelled (label, inner) -> (begin
let ({ state = inside; target = target; _ } : breakable_entered_result) = (breakable_entered (state) ~kind:(Labelled) ~labels:((Rlist.of_list [ label ]))) in

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 596) *)
let done_ = (statement_compiled (inside) (inner)) in
let ops = (resolved ((done_ : compiled).ops) ~offset:(0) ~exit:((Emitted_ops.len ((done_ : compiled).ops))) ~next:(None) ~target:(target)) in
(compiled ((breakable_left ((done_ : compiled).state))) (ops))
end)
| Ast.Empty -> ((compiled (state) (Emitted_ops.empty))))

and block (state : state) (tree_block : Ast.block) : compiled =
(match tree_block.scope with
| None -> ((statement_list (state) (tree_block.statements)))
| Some { Ast.names = scope_names; _ } -> (begin
let names = Rlist.of_list scope_names in
let entered = (entered_scope (state) (({ names = names; kinds = (kinds_of (names) (tree_block.statements)); parameters = 0; capture = tree_block.captures; boxes = At_entry } : layout))) in
let body = (block_body ((entered : compiled).state) (tree_block.statements)) in
(compiled ((left_scope ((body : compiled).state))) ((Emitted_ops.concat ((entered : compiled).ops) ((body : compiled).ops))))
end))

and declarations (state : state) (declarators : Ast.declarator list) : compiled =
begin
let state' = ref (state) in
let ops = ref (Emitted_ops.empty) in
List.iter (fun (declarator : Ast.declarator) ->
begin
(match (declarator.pattern, declarator.init) with
| (Ast.Leaf (Ast.To_name (_, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 629) *)
at)), init) -> (begin
let value = (match init with
| Some (tree) -> ((expression_compiled (!state') (tree)))
| None -> (({ state = !state'; ops = (Emitted_ops.of_list [ Do (Bytecode.Push_undefined) ]) } : compiled))) in
let declared = (name_declared ((value : compiled).state) ~slot:(slot) ~at:(at)) in
state' := (with_ready ((declared : compiled).state) (slot));
ops := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 636) *)
(Emitted_ops.concat (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 636) *)
(Emitted_ops.concat (!ops) ((value : compiled).ops))) ((declared : compiled).ops));
()
end)
| (pattern, Some (tree)) -> (begin
let value = (expression_compiled (!state') (tree)) in
let bound = (pattern_bound ((value : compiled).state) (pattern) (({ how = Declaring; origin = Value_rules.Written (tree); at = declarator.position } : pattern_binding))) in
state' := (bound : compiled).state;
ops := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 642) *)
(Emitted_ops.concat (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 642) *)
(Emitted_ops.concat (!ops) ((value : compiled).ops))) ((bound : compiled).ops));
()
end)
| (_, None) -> ((Crash.crash "Compile.declarations: Parser.declarators gives every pattern a value")))
end) declarators;
(compiled (!state') (!ops))
end

and exit_compiled (state : state) ~leaving:(leaving) ~label:(label) : compiled =
begin
let target = (exit_target (state) ~leaving:(leaving) ~label:(label)) in
let breakable = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 655) *)
(match (Rlist.get ((state).breakables) (target)) with Ok value -> value | Error _ -> (Crash.crash "Compile.exit_compiled: a breakable the compiler has")) in
let left = (tries_left (state) ((breakable : breakable).tries)) in
let jump = (match leaving with
| Breaking -> (Exit (target))
| Continuing -> (Next (target))) in
(compiled ((left : compiled).state) ((Emitted_ops.append ((left : compiled).ops) (jump))))
end

and tries_left (state : state) (down_to : int) : compiled =
begin
let tries = (state : state).tries in
let state' = ref (state) in
let ops = ref (Emitted_ops.empty) in
let at = ((Rlist.len (tries))) in
let rec loop_1 at =
(if (U64.is_gt (at) (down_to)) then (begin
let at = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 463) *)
(U64.minus (at) (1)) in
let region = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 464) *)
(match (Rlist.get (tries) (at)) with Ok value -> value | Error _ -> (Crash.crash "Compile.tries_left: a try around the code")) in
let leave = (match (region).handler with
| Waiting -> ((Emitted_ops.of_list [ Do (Bytecode.Leave_try) ]))
| Gone -> (Emitted_ops.empty)) in
ops := (Emitted_ops.concat (!ops) (leave));
(match (region).finally with
| Some (final_block) -> (begin
let scopes = (!state' : state).scopes in

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 473) *)
let done_ = (block ((let evaluated_2 = (Rlist.take_first (tries) (at)) in
let evaluated_3 = (Rlist.take_first (scopes) ((region : try_region).scopes)) in
({ (!state') with tries = evaluated_2; scopes = evaluated_3 } : state))) (final_block)) in
state' := ({ ((done_ : compiled).state) with tries = tries; scopes = scopes } : state);
ops := (Emitted_ops.concat (!ops) ((done_ : compiled).ops));
()
end)
| None -> (()));
(loop_1 (at))
end)
else ((compiled (!state') (!ops))))
in
loop_1 at
end

(* port-suspect 4 long-function: 68 lines (Roc line 694) *)
and for_loop (state : state) (loop : Ast.for_loop) : compiled =
begin
let names = Rlist.of_list loop.names in
let entered = (entered_scope (state) (({ names = names; kinds = (kinds_of (names) ([ loop.init ])); parameters = 0; capture = loop.captures; boxes = At_entry } : layout))) in
let begun = (statement_compiled ((entered : compiled).state) (loop.init)) in
let tested = (match loop.test with
| Some (tree) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 708) *)
let done_ = (expression_compiled ((begun : compiled).state) (tree)) in
(Some (done_) : for_loop_always_tested)
end)
| None -> (None)) in
let tested_state = (match tested with
| Some (
(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 714) *)
done_) -> ((done_ : compiled).state)
| None -> ((begun : compiled).state)) in
let ({ state = inside; target = target; _ } : breakable_entered_result) = (breakable_entered (tested_state) ~kind:(Loop) ~labels:((Rlist.of_list loop.labels))) in
let body_done = (statement_compiled (inside) (loop.body)) in
let passed = ({ (body_done) with state = (breakable_left ((body_done : compiled).state)) } : compiled) in
let scope = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 723) *)
(match (Rlist.last (((passed : compiled).state : state).scopes)) with Ok value -> value | Error _ -> (Crash.crash "Compile.for_loop: the loop's scope is open")) in
let copies = (Rlist.keep_oks ((scope).places) ((fun place ->
(match place with
| Bytecode.Boxed (slot) -> (Some (Do (Bytecode.Copy_box (slot))))
| Bytecode.Slot (_) -> (None))))) in
let updated = (match loop.update with
| Some (tree) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 732) *)
let done_ = (expression_compiled ((passed : compiled).state) (tree)) in
({ state = (done_ : compiled).state; ops = (Emitted_ops.append ((done_ : compiled).ops) (Do (Bytecode.Pop))) } : compiled)
end)
| None -> (({ state = (passed : compiled).state; ops = Emitted_ops.empty } : compiled))) in
let head = (Emitted_ops.concat ((entered : compiled).ops) ((begun : compiled).ops)) in
let test_ops = (match tested with
| Some (
(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 739) *)
done_) -> ((done_ : compiled).ops)
| None -> (Emitted_ops.empty)) in
let b = (Emitted_ops.len ((passed : compiled).ops)) in
let tail = (Emitted_ops.concat ((Emitted_ops.of_list (Rlist.to_list copies))) ((updated : compiled).ops)) in
let check = (if (Emitted_ops.is_empty (test_ops)) then (begin
0
end)
else (begin
(U64.plus ((Emitted_ops.len (test_ops))) (1))
end)) in
let total = (U64.plus ((U64.plus ((U64.plus (check) (b))) ((Emitted_ops.len (tail))))) (1)) in
let check_ops = (if (Emitted_ops.is_empty (test_ops)) then (begin
Emitted_ops.empty
end)
else (begin
(Emitted_ops.append (test_ops) (Do (Bytecode.Jump_if_false ((U64.plus ((U64.plus (b) ((Emitted_ops.len (tail))))) (1))))))
end)) in
let ops = (Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.concat (check_ops) ((resolved ((passed : compiled).ops) ~offset:(check) ~exit:(total) ~next:(Some ((U64.plus (check) (b)))) ~target:(target))))) (tail))) (Do (Bytecode.Loop (total)))) in
(compiled ((left_scope ((updated : compiled).state))) ((Emitted_ops.concat (head) (ops))))
end

and for_of_loop (state : state) (loop : Ast.for_of_loop) : compiled =
begin
let walked = (expression_compiled (state) (loop.iterable)) in
let ({ state = placed; slot = hidden; _ } : with_hidden_slots_result) = (with_hidden_slots ((walked : compiled).state) (2)) in
let head = (Emitted_ops.concat ((walked : compiled).ops) ((ops_of ((Rlist.of_list [ (Bytecode.Iter_start { source = loop.iterable; at = loop.position }); Bytecode.Set_local (hidden); Bytecode.Push_number (0.0); Bytecode.Set_local ((U64.plus (hidden) (1))) ]))))) in
let names = Rlist.of_list loop.names in
let entered = (entered_scope (placed) (({ names = names; kinds = (Rlist.map (names) ((fun _ ->
(kind_of_binding (loop.binding))))); parameters = 0; capture = loop.captures; boxes = At_entry } : layout))) in
let declared = (pattern_bound ((entered : compiled).state) (loop.pattern) (({ how = Declaring; origin = Value_rules.Nested; at = loop.position } : pattern_binding))) in
let ({ state = inside; target = target; _ } : breakable_entered_result) = (breakable_entered ((declared : compiled).state) ~kind:(Loop) ~labels:((Rlist.of_list loop.labels))) in
let passed = (statement_compiled (inside) (loop.body)) in
let pass = (Emitted_ops.concat ((Emitted_ops.concat ((entered : compiled).ops) ((declared : compiled).ops))) ((passed : compiled).ops)) in
let total = (U64.plus ((U64.plus (1) ((Emitted_ops.len (pass))))) (1)) in
let start = (let evaluated_1 = (Emitted_ops.of_list [ Do ((Bytecode.Iter_next { slot = hidden; exit = (U64.plus ((Emitted_ops.len (pass))) (1)) })) ]) in
let evaluated_2 = (resolved (pass) ~offset:(1) ~exit:(total) ~next:(Some (0)) ~target:(target)) in
(Emitted_ops.concat (evaluated_1) (evaluated_2))) in
(compiled ((left_scope ((breakable_left ((passed : compiled).state))))) ((Emitted_ops.concat (head) ((Emitted_ops.append (start) (Do (Bytecode.Loop (total))))))))
end

(* port-suspect 4 long-function: 85 lines (Roc line 915) *)
and switch_compiled (state : state) (switch : Ast.switch_statement) : compiled =
begin
let subject = (expression_compiled (state) (switch.discriminant)) in
let ({ state = placed; slot = held; _ } : with_hidden_slots_result) = (with_hidden_slots ((subject : compiled).state) (1)) in
let statements = (List.concat_map (fun (each : Ast.case) -> each.statements) switch.cases) in
let entered = (match switch.scope with
| Some { Ast.names = scope_names; _ } -> (begin
let names = Rlist.of_list scope_names in
(entered_scope (placed) (({ names = names; kinds = (kinds_of (names) (statements)); parameters = (Rlist.len (names)); capture = true; boxes = At_entry } : layout)))
end)
| None -> (({ state = placed; ops = Emitted_ops.empty } : compiled))) in
let hoisted = (hoisted_functions ((entered : compiled).state) (statements)) in
let ({ state = inside; target = target; _ } : breakable_entered_result) = (breakable_entered ((hoisted : compiled).state) ~kind:(Switch) ~labels:(Rlist.empty)) in
let state' = ref (inside) in
let tests' = ref (Rlist.empty) in
List.iter (fun (each : Ast.case) ->
begin
(match each.test with
| Some (tree) -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 939) *)
let done_ = (expression_compiled (!state') (tree)) in
state' := (done_ : compiled).state;
tests' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 941) *)
(Rlist.append (!tests') ((Some ((done_ : compiled).ops) : switch_compiled_default_tested)));
()
end)
| None -> (begin
tests' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 944) *)
(Rlist.append (!tests') (None));
()
end))
end) switch.cases;
let bodies' = ref (Rlist.empty) in
List.iter (fun (each : Ast.case) ->
begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 950) *)
let done_ = (statement_list (!state') (each.statements)) in
state' := (done_ : compiled).state;
bodies' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 952) *)
(Rlist.append (!bodies') ((done_ : compiled).ops));
()
end) switch.cases;
let bodies = !bodies' in
let tests = !tests' in
let test_lengths = (Rlist.map (tests) ((fun test ->
(match test with
| Some (ops) -> ((U64.plus ((Emitted_ops.len (ops))) (2)))
| None -> (0))))) in
let tests_length = (U64.plus ((Rlist.sum ~plus:U64.plus ~zero:0 (test_lengths))) (1)) in
(* Each body's start: the lengths of the bodies before it, summed as
   they go. *)
let body_starts = (let start = ref 0 in
Rlist.map bodies (fun ops ->
let here = !start in
start := U64.plus here (Emitted_ops.len ops);
here)) in
let bodies_length = (Rlist.sum ~plus:U64.plus ~zero:0 ((Rlist.map (bodies) ((fun ops ->
(Emitted_ops.len (ops))))))) in
let test_ops' = ref (Emitted_ops.empty) in
let at = ref (0) in
let default = ref (None) in
let index' = ref (0) in
Rlist.iter (tests) (fun test ->
begin
(match test with
| Some (ops) -> (begin
at := (U64.plus ((U64.plus (!at) ((Emitted_ops.len (ops))))) (2));
let start = (U64.plus (tests_length) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 976) *)
(match (Rlist.get (body_starts) (!index')) with Ok value -> value | Error _ -> (Crash.crash "Compile.switch_compiled: a case's statements")))) in
test_ops' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 977) *)
(Emitted_ops.append (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 977) *)
(Emitted_ops.concat (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 977) *)
(Emitted_ops.concat (!test_ops') ((Emitted_ops.of_list [ Do (Bytecode.Load_local (held)) ])))) (ops))) (Do (Bytecode.Jump_if_same (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 977) *)
(U64.minus (start) (!at))))));
()
end)
| None -> (begin
default := Some (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 980) *)
(match (Rlist.get (body_starts) (!index')) with Ok value -> value | Error _ -> (Crash.crash "Compile.switch_compiled: a case's statements")));
()
end));
index' := ((!index') + (1));
()
end);
let otherwise = (match !default with
| Some (start) -> (start)
| None -> (bodies_length)) in
let test_ops = (Emitted_ops.append (!test_ops') (Do (Bytecode.Jump (otherwise)))) in
let body_ops = (resolved ((Rlist.fold_left Emitted_ops.concat Emitted_ops.empty bodies)) ~offset:(0) ~exit:(bodies_length) ~next:(None) ~target:(target)) in
let done_state = (breakable_left (!state')) in
let left = (match switch.scope with
| Some (_) -> ((left_scope (done_state)))
| None -> (done_state)) in
let head = (Emitted_ops.concat ((Emitted_ops.concat ((subject : compiled).ops) ((Emitted_ops.of_list [ Do (Bytecode.Set_local (held)) ])))) ((Emitted_ops.concat ((entered : compiled).ops) ((hoisted : compiled).ops)))) in
(compiled (left) ((Emitted_ops.concat ((Emitted_ops.concat (head) (test_ops))) (body_ops))))
end

(* port-suspect 4 long-function: 66 lines (Roc line 811) *)
and try_compiled (state : state) (({ block = tried; handler = handler; finalizer = finalizer } : Ast.try_statement) : Ast.try_statement) : compiled =
begin
let outer = (state : state).tries in
let has_finally = (match finalizer with
| Some (_) -> (true)
| None -> (false)) in
let level = (Rlist.len ((state : state).scopes)) in
let tried_done = (block (({ (state) with tries = (Rlist.append (outer) (({ handler = Waiting; finally = finalizer; scopes = level } : try_region))) } : state)) (tried)) in
let after_tried = ({ ((tried_done : compiled).state) with tries = outer } : state) in
let caught = (match handler with
| Some (clause) -> (begin
let waiting = (if has_finally then (begin
Waiting
end)
else (begin
Gone
end)) in

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 827) *)
let done_ = (catch_compiled (({ (after_tried) with tries = (Rlist.append (outer) (({ handler = waiting; finally = finalizer; scopes = level } : try_region))) } : state)) (clause)) in
(Caught { state = ({ ((done_ : compiled).state) with tries = outer } : state); ops = (done_ : compiled).ops })
end)
| None -> (Uncaught)) in
let after_caught = (match caught with
| Caught (
(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 833) *)
done_) -> ((done_ : compiled).state)
| Uncaught -> (after_tried)) in
(match finalizer with
| None -> ((match caught with
| Caught (
(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 838) *)
done_) -> (begin
let a = (tried_done : compiled).ops in
let b = (done_ : compiled).ops in
let ops = (Emitted_ops.concat ((Emitted_ops.append ((Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.of_list [ Do ((Bytecode.Enter_try { handler = (U64.plus ((Emitted_ops.len (a))) (2)); kind = Bytecode.Catching })) ])) (a))) (Do (Bytecode.Leave_try)))) (Do (Bytecode.Jump ((Emitted_ops.len (b))))))) (b)) in
(compiled (after_caught) (ops))
end)
| Uncaught -> ((Crash.crash "Compile.try_compiled: Parser.statement gives a try a catch or a finally"))))
| Some (final_block) -> (begin
let ({ state = placed; slot = held; _ } : with_hidden_slots_result) = (with_hidden_slots (after_caught) (3)) in
let on_throw = (block (placed) (final_block)) in
let on_end = (block ((on_throw : compiled).state) (final_block)) in
let thrown = (Emitted_ops.append ((let evaluated_1 = (let evaluated_1 = (Emitted_ops.append ((Emitted_ops.concat ((ops_of ((let evaluated_1 = Bytecode.Set_local ((U64.plus (held) (2))) in
let evaluated_2 = Bytecode.Set_local ((U64.plus (held) (1))) in
(Rlist.of_list [ evaluated_1; evaluated_2; Bytecode.Set_local (held) ]))))) ((on_throw : compiled).ops))) (Do (Bytecode.Load_local (held)))) in
let evaluated_2 = Do (Bytecode.Load_local ((U64.plus (held) (1)))) in
(Emitted_ops.append (evaluated_1) (evaluated_2))) in
let evaluated_2 = Do (Bytecode.Load_local ((U64.plus (held) (2)))) in
(Emitted_ops.append (evaluated_1) (evaluated_2)))) (Do (Bytecode.Rethrow))) in
let a = (tried_done : compiled).ops in
let caught_ops = (match caught with
| Caught (
(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 859) *)
done_) -> (begin
let b = (done_ : compiled).ops in
(Emitted_ops.append ((Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.of_list [ Do ((Bytecode.Enter_try { handler = (U64.plus ((Emitted_ops.len (b))) (2)); kind = Bytecode.Finishing })) ])) (b))) (Do (Bytecode.Leave_try)))) (Do (Bytecode.Jump ((Emitted_ops.len (thrown))))))
end)
| Uncaught -> (Emitted_ops.empty)) in
let first_kind = (match caught with
| Caught (_) -> (Bytecode.Catching)
| Uncaught -> (Bytecode.Finishing)) in
let tried_ops = (let evaluated_1 = (Emitted_ops.append ((Emitted_ops.concat ((Emitted_ops.of_list [ Do ((Bytecode.Enter_try { handler = (U64.plus ((Emitted_ops.len (a))) (2)); kind = first_kind })) ])) (a))) (Do (Bytecode.Leave_try))) in
let evaluated_2 = Do (Bytecode.Jump ((U64.plus ((Emitted_ops.len (caught_ops))) ((Emitted_ops.len (thrown)))))) in
(Emitted_ops.append (evaluated_1) (evaluated_2))) in
let ops = (Emitted_ops.concat ((Emitted_ops.concat ((Emitted_ops.concat (tried_ops) (caught_ops))) (thrown))) ((on_end : compiled).ops)) in
(compiled ((on_end : compiled).state) (ops))
end))
end

and catch_compiled (state : state) (clause : Ast.catch_clause) : compiled =
(match clause.bound with
| None -> (begin
let body = (block (state) (clause.body)) in
(compiled ((body : compiled).state) ((Emitted_ops.concat ((Emitted_ops.of_list [ Do (Bytecode.Pop) ])) ((body : compiled).ops))))
end)
| Some (pattern, _) -> (begin
let names = Rlist.of_list (Ast.pattern_names pattern) in
let entered = (entered_scope (state) (({ names = names; kinds = (Rlist.map (names) ((fun _ ->
Bytecode.Mutable))); parameters = 0; capture = clause.captures; boxes = At_entry } : layout))) in
let bound = (pattern_bound ((entered : compiled).state) (pattern) (({ how = Declaring; origin = Value_rules.Nested; at = clause.position } : pattern_binding))) in
let body = (block ((bound : compiled).state) (clause.body)) in
(compiled ((left_scope ((body : compiled).state))) ((Emitted_ops.concat ((Emitted_ops.concat ((entered : compiled).ops) ((bound : compiled).ops))) ((body : compiled).ops))))
end))

and while_loop (state : state) (({ test; body; order; labels } : Ast.while_loop) : Ast.while_loop) : compiled =
begin
let tested = (expression_compiled (state) (test)) in
let ({ state = inside; target = target; _ } : breakable_entered_result) = (breakable_entered ((tested : compiled).state) ~kind:(Loop) ~labels:((Rlist.of_list labels))) in
let passed = (statement_compiled (inside) (body)) in
let t = (Emitted_ops.len ((tested : compiled).ops)) in
let b = (Emitted_ops.len ((passed : compiled).ops)) in
let ops = (match order with
| Ast.Test_first -> (begin
let total = (U64.plus ((U64.plus ((U64.plus (t) (1))) (b))) (1)) in
(Emitted_ops.append ((let evaluated_1 = (Emitted_ops.append ((tested : compiled).ops) (Do (Bytecode.Jump_if_false ((U64.plus (b) (1)))))) in
let evaluated_2 = (resolved ((passed : compiled).ops) ~offset:((U64.plus (t) (1))) ~exit:(total) ~next:(Some (0)) ~target:(target)) in
(Emitted_ops.concat (evaluated_1) (evaluated_2)))) (Do (Bytecode.Loop (total))))
end)
| Ast.Test_after -> (begin
let total = (U64.plus ((U64.plus (b) (t))) (2)) in
(Emitted_ops.append ((Emitted_ops.append ((Emitted_ops.concat ((resolved ((passed : compiled).ops) ~offset:(0) ~exit:(total) ~next:(Some (b)) ~target:(target))) ((tested : compiled).ops))) (Do (Bytecode.Jump_if_false (1))))) (Do (Bytecode.Loop (total))))
end)) in
(compiled ((breakable_left ((passed : compiled).state))) (ops))
end

let program (tree : Ast.program) : (Bytecode.program, program_error) result =
(match (begin
let names = (match tree.scope with
| Some { Ast.names = scope_names; _ } -> (Rlist.of_list scope_names)
| None -> ((Crash.crash "Compile.program: Parser.program_of gives a program its own scope"))) in
let begun = ({ codes = Rlist.empty; functions = (Rlist.of_list [ no_function_yet ]); scopes = Rlist.empty; breakables = Rlist.empty; tries = Rlist.empty } : state) in
let entered = (entered_scope (begun) (({ names = names; kinds = (kinds_of (names) (tree.statements)); parameters = 0; capture = tree.captures; boxes = At_call } : layout))) in
let frame = (match (Rlist.find_first_index (names) ((fun name ->
(Rstr.is_eq (name) ("frame"))))) with
| Ok (index) -> (begin
let scope = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 71) *)
(match (Rlist.last (((entered : compiled).state : state).scopes)) with Ok value -> value | Error _ -> (Crash.crash "Compile.program: the program's scope was just entered")) in
Some (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 72) *)
(match (Rlist.get ((scope).places) (index)) with Ok value -> value | Error _ -> (Crash.crash "Compile.program: a scope has a place for each of its names")))
end)
| Error (No_match) -> (None)) in
let body = (block_body ((entered : compiled).state) (tree.statements)) in
let code = (finished_code ((body : compiled).state) ~ops:((Emitted_ops.append ((body : compiled).ops) (Do (Bytecode.Finish)))) ~arguments:(Bytecode.Each (0)) ~form:(Ast.Ordinary)) in
({ codes = Rlist.to_array (Rlist.append (((body : compiled).state).codes) (code)); main = (Rlist.len (((body : compiled).state).codes)); frame = frame } : Bytecode.program)
end) with value -> Ok value | exception Fault error -> Error error)
