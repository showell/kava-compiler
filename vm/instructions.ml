(* Cut over from the transpiler's output for js/roc/Instructions.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type naming = Written of Ast.expression | Shown

type receiving = Given of Heap.value | Not_given

type calling = { count : int; result_at : int; naming : naming; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 687) *)
at : Lexer.source_position; receiving : receiving }

type received = { machine : Machine.machine; count : int }

type combined_argument = 
(* port-suspect 2 anonymous-record-type: named for the record combined takes as argument (Roc line 144) *)
{ operator : Ast.binary_operator; left : Heap.value; right : Heap.value; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 144) *)
at : Lexer.source_position }

type template_joined_argument = 
(* port-suspect 2 anonymous-record-type: named for the record template_joined takes as argument (Roc line 157) *)
{ piece : Rstr.t; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 157) *)
at : Lexer.source_position }

type skipped_if_argument = 
(* port-suspect 2 anonymous-union-type: named for the union skipped_if takes as argument (Roc line 188) *)
Falsy | Truthy | Defined | Not_undefined

type destructurable_checked_argument = 
(* port-suspect 2 anonymous-record-type: named for the record destructurable_checked takes as argument (Roc line 336) *)
Bytecode.op_check_destructurable

type boxed_updated_argument = 
(* port-suspect 2 anonymous-record-type: named for the record boxed_updated takes as argument (Roc line 410) *)
Bytecode.op_update_boxed

type own_property_result = 
(* port-suspect 2 anonymous-union-type: named for the union own_property takes as result (Roc line 592) *)
Heap.value option

type stored_argument = 
(* port-suspect 2 anonymous-record-type: named for the record stored takes as argument (Roc line 622) *)
{ key : Heap.value; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 622) *)
at : Lexer.source_position }

type closure_made_argument = 
(* port-suspect 2 anonymous-record-type: named for the record closure_made takes as argument (Roc line 666) *)
Bytecode.op_make_closure

type closure_entered_argument = 
(* port-suspect 2 anonymous-record-type: named for the record closure_entered takes as argument (Roc line 731) *)
{ environment : int; calling : calling }

type frame_filled_argument = 
(* port-suspect 2 anonymous-record-type: named for the record frame_filled takes as argument (Roc line 779) *)
{ code : Bytecode.code; given : int; boxes : int Rlist.t }

type constructed_argument = 
(* port-suspect 2 anonymous-record-type: named for the record constructed takes as argument (Roc line 889) *)
{ count : int; callee : Ast.expression; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 889) *)
at : Lexer.source_position }

type timer_set_argument = 
(* port-suspect 2 anonymous-record-type: named for the record timer_set takes as argument (Roc line 901) *)
{ repeats : Events.timer_requested_repeats; arguments : Heap.value Rlist.t; calling : calling }

type stored_elsewhere_item_property = 
(* port-suspect 2 anonymous-union-type: named for the union stored builds (Roc line 629) *)
Elsewhere | Item of int * int | Property of int * Rstr.t

let instance_tested (machine : Machine.machine) (name : Rstr.t) : Machine.machine =
begin
let is_instance = (match (Machine.value_at (machine) (2)) with
| Heap.Reference (id) -> ((match (Heap.cell_at ((machine : Machine.machine).cells) (id)) with
| Heap.Instance (
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 43) *)
class_, _) -> ((Rlist.contains ~eq:Rstr.is_eq ((class_ : Heap.class_).names) (name)))
| _ -> (false)))
| _ -> (false)) in
(Machine.replaced (machine) (2) (Heap.Boolean (is_instance)))
end

let missing_name (machine : Machine.machine) (name : Rstr.t) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 52) *)
at : Lexer.source_position) : Machine.machine =
begin
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
(Machine.with_got (rest) ((Value_rules.missing_name_got ((Machine.shell (cells) (rest))) (name) (at))) ((rest : Machine.machine).top))
end

let boxed_loaded (machine : Machine.machine) (({ slot = slot; name = name; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 60) *)
at; _ } : Bytecode.named) : Bytecode.named) : Machine.machine =
(match (Machine.box_content (machine) ((Machine.box_of (machine) (slot)))) with
| Some (value) -> ((Machine.pushed (machine) (value)))
| None -> ((Machine.with_error (machine) (Heap.Reference_error) ((Value_rules.unready_message (name))) (at))))

let boxed_peeked (machine : Machine.machine) (slot : int) : Machine.machine =
(match (Machine.box_content (machine) ((Machine.box_of (machine) (slot)))) with
| Some (value) -> ((Machine.pushed (machine) (value)))
| None -> ((Machine.pushed (machine) (Heap.Undefined))))

let boxed_stored (machine : Machine.machine) (({ slot = slot; name = name; kind = kind; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 79) *)
at; _ } : Bytecode.assigned) : Bytecode.assigned) : Machine.machine =
begin
let box = (Machine.box_of (machine) (slot)) in
(match ((Machine.box_content (machine) (box)), kind) with
| (None, _) -> ((Machine.with_error (machine) (Heap.Reference_error) ((Value_rules.unready_message (name))) (at)))
| (Some (_), Bytecode.Fixed) -> ((Machine.with_error (machine) (Heap.Type_error) ("Assignment to constant variable.") (at)))
| (Some (_), Bytecode.Mutable) -> ((Machine.with_box (machine) (box) ((Machine.value_at (machine) (1)))))
| (Some (_), Bytecode.Self_name) -> ((Crash.crash "Instructions: Compile refuses a SelfName's write")))
end

let boxed_set (machine : Machine.machine) (slot : int) : Machine.machine =
(Machine.dropped ((let evaluated_2 = (Machine.box_of (machine) (slot)) in
let evaluated_3 = (Machine.value_at (machine) (1)) in
(Machine.with_box (machine) (evaluated_2) (evaluated_3)))) (1))

let box_made (machine : Machine.machine) (slot : int) : Machine.machine =
begin
let ({ machine = made; id = id; _ } : Machine.placed) = (Machine.placed (machine) (Heap.Unready_variable)) in
(Machine.with_slot (made) (slot) (Heap.Reference (id)))
end

let box_copied (machine : Machine.machine) (slot : int) : Machine.machine =
begin
let cell = (match (Machine.box_content (machine) ((Machine.box_of (machine) (slot)))) with
| Some (value) -> (Heap.Variable (value))
| None -> (Heap.Unready_variable)) in
let ({ machine = made; id = id; _ } : Machine.placed) = (Machine.placed (machine) (cell)) in
(Machine.with_slot (made) (slot) (Heap.Reference (id)))
end

let unary (machine : Machine.machine) (operator : Ast.unary_operator) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 116) *)
at : Lexer.source_position) : Machine.machine =
begin
let operand = (Machine.value_at (machine) (1)) in
(match (operator, operand) with
| (Ast.Not, _) -> ((Machine.replaced (machine) (1) (Heap.Boolean ((not ((Value_rules.is_truthy (operand))))))))
| (Ast.Type_of, _) -> ((Machine.replaced (machine) (1) (Heap.Text ((Text_value.of_string ((Value_rules.type_of ((machine : Machine.machine).cells) (operand))))))))
| (Ast.Negate, Heap.Number (number)) -> ((Machine.replaced (machine) (1) (Heap.Number ((F64.negate (number))))))
| (Ast.Plus, Heap.Number (number)) -> ((Machine.replaced (machine) (1) (Heap.Number (number))))
| (Ast.Bit_not, Heap.Number (number)) -> ((Machine.replaced (machine) (1) (Heap.Number ((Value_rules.bit_not (number))))))
| _ -> (begin
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
(let evaluated_2 = (Value_rules.unary ((Machine.shell (cells) (rest))) (operator) (operand) (at)) in
let evaluated_3 = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 127) *)
(U64.minus ((rest : Machine.machine).top) (1)) in
(Machine.with_got (rest) (evaluated_2) (evaluated_3)))
end))
end

let combined (machine : Machine.machine) ~operator:(operator) ~left:(left) ~right:(right) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 145) *)
at) : Machine.machine =
(match operator with
| Ast.Strict_equal -> ((Machine.replaced (machine) (2) (Heap.Boolean ((Value_rules.is_strictly_equal (left) (right))))))
| Ast.Strict_not_equal -> ((Machine.replaced (machine) (2) (Heap.Boolean ((not ((Value_rules.is_strictly_equal (left) (right))))))))
| _ -> (begin
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
(let evaluated_2 = (Value_rules.binary ((Machine.shell (cells) (rest))) (operator) (left) (right) (at)) in
let evaluated_3 = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 151) *)
(U64.minus ((rest : Machine.machine).top) (2)) in
(Machine.with_got (rest) (evaluated_2) (evaluated_3)))
end))

let binary (machine : Machine.machine) (operator : Ast.binary_operator) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 133) *)
at : Lexer.source_position) : Machine.machine =
begin
let right = (Machine.value_at (machine) (1)) in
let left = (Machine.value_at (machine) (2)) in
(match (left, right) with
| (Heap.Number (x), Heap.Number (y)) -> ((Machine.replaced (machine) (2) ((Value_rules.arithmetic (operator) (x) (y)))))
| _ -> ((combined (machine) ~operator:(operator) ~left:(left) ~right:(right) ~at:(at))))
end

let template_joined (machine : Machine.machine) ~piece:(piece) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 158) *)
at) : Machine.machine =
begin
let part = (Machine.value_at (machine) (1)) in
(match (Value_rules.text_of ((machine : Machine.machine).cells) (part)) with
| Ok (phrase) -> (begin
let taken = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 162) *)
(match (Rlist.replace ((machine : Machine.machine).stack) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 162) *)
(U64.minus ((machine : Machine.machine).top) (2))) (Heap.Null)) with Ok value -> value | Error _ -> (Crash.crash "Instructions.template_joined: a template's text so far is on the stack")) in
let so_far = (match (taken : _ Rlist.replaced).prev with
| Heap.Text (text) -> ((Text_value.to_string (text)))
| _ -> ((Crash.crash "Instructions.template_joined: a template's text so far is text"))) in
let grown = ({ (machine) with stack = (taken : _ Rlist.replaced).list } : Machine.machine) in
(Machine.replaced (grown) (2) (Heap.Text ((Text_value.of_string ((Rstr.concat (
(* port-suspect 3 quadratic-string-build: a Str taken out of a list and grown, copied whole here (Heap.Value's Text payload; the builder rule takes record fields only) (Roc line 168) *)
(Rstr.concat (so_far) (phrase))) (piece)))))))
end)
| Error (Inspect.Unsupported (why)) -> ((Machine.with_fault (machine) (((why) ^ ((Value_rules.line_note (at))))))))
end

let jumped_if_false (machine : Machine.machine) (count : int) : Machine.machine =
begin
let test = (Machine.value_at (machine) (1)) in
let popped = (Machine.dropped (machine) (1)) in
(if (Value_rules.is_truthy (test)) then (begin
popped
end)
else (begin
({ (popped) with pc = (U64.plus ((popped : Machine.machine).pc) (count)) } : Machine.machine)
end))
end

let skipped_if (machine : Machine.machine) (count : int) (settles : skipped_if_argument) : Machine.machine =
begin
let subject = (Machine.value_at (machine) (1)) in
let settled = (match settles with
| Falsy -> ((not ((Value_rules.is_truthy (subject)))))
| Truthy -> ((Value_rules.is_truthy (subject)))
| Defined -> ((not ((Value_rules.is_nullish (subject)))))
| Not_undefined -> (((subject) <> (Heap.Undefined)))) in
(if settled then (begin
({ (machine) with pc = (U64.plus ((machine : Machine.machine).pc) (count)) } : Machine.machine)
end)
else (begin
(Machine.dropped (machine) (1))
end))
end

let jumped_if_same (machine : Machine.machine) (count : int) : Machine.machine =
begin
let same = (let evaluated_1 = (Machine.value_at (machine) (2)) in
let evaluated_2 = (Machine.value_at (machine) (1)) in
(Value_rules.is_strictly_equal (evaluated_1) (evaluated_2))) in
let popped = (Machine.dropped (machine) (2)) in
(if same then (begin
({ (popped) with pc = (U64.plus ((popped : Machine.machine).pc) (count)) } : Machine.machine)
end)
else (begin
popped
end))
end

let shorted_if_nullish (machine : Machine.machine) (count : int) : Machine.machine =
(if (Value_rules.is_nullish ((Machine.value_at (machine) (1)))) then (begin
let shorted = (Machine.replaced (machine) (1) (Heap.Undefined)) in
({ (shorted) with pc = (U64.plus ((shorted : Machine.machine).pc) (count)) } : Machine.machine)
end)
else (begin
machine
end))

let caught (machine : Machine.machine) (boxed : Value_rules.throw) (floor : int) : Machine.machine =
(if (U64.is_eq ((machine : Machine.machine).handler_count) (0)) then (begin
machine
end)
else (begin
let handler = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 238) *)
(match (Rlist.get ((machine : Machine.machine).handlers) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 238) *)
(U64.minus ((machine : Machine.machine).handler_count) (1)))) with Ok value -> value | Error _ -> (Crash.crash "Instructions.caught: a handler waits")) in
(if (U64.is_lt ((handler : Machine.handler).depth) (floor)) then (begin
machine
end)
else (begin
let ({ value = value; site = site; _ } : Value_rules.throw) = boxed in
let back = ({ (machine) with status = Machine.Running; handler_count = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 246) *)
(U64.minus ((machine : Machine.machine).handler_count) (1)); depth = (handler : Machine.handler).depth; code = (handler : Machine.handler).code; pc = (handler : Machine.handler).pc; base = (handler : Machine.handler).base } : Machine.machine) in
let cleared = (Machine.dropped (back) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 252) *)
(U64.minus ((back : Machine.machine).top) ((handler : Machine.handler).top)))) in
(match (handler : Machine.handler).kind with
| Bytecode.Catching -> ((Machine.pushed (cleared) (value)))
| Bytecode.Finishing -> ((Machine.pushed ((let evaluated_1 = (Machine.pushed (cleared) (Heap.Number ((U64.to_f64 ((site : Lexer.source_position).line))))) in
let evaluated_2 = Heap.Number ((U64.to_f64 ((site : Lexer.source_position).column))) in
(Machine.pushed (evaluated_1) (evaluated_2)))) (value))))
end))
end))

let try_entered (machine : Machine.machine) (handler : int) (kind : Bytecode.handling) : Machine.machine =
begin
let waiting = ({ depth = (machine : Machine.machine).depth; code = (machine : Machine.machine).code; pc = (U64.plus ((machine : Machine.machine).pc) (handler)); base = (machine : Machine.machine).base; top = (machine : Machine.machine).top; kind = kind } : Machine.handler) in
let handlers = (if (U64.is_lt ((machine : Machine.machine).handler_count) ((Rlist.len ((machine : Machine.machine).handlers)))) then (begin

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 271) *)
(match (Rlist.set ((machine : Machine.machine).handlers) ((machine : Machine.machine).handler_count) (waiting)) with Ok value -> value | Error _ -> (Crash.crash "Instructions.try_entered: below the handlers' end"))
end)
else (begin
(Rlist.append ((machine : Machine.machine).handlers) (waiting))
end)) in
({ (machine) with handlers = handlers; handler_count = (U64.plus ((machine : Machine.machine).handler_count) (1)) } : Machine.machine)
end

let held_place (held : Heap.value) : int =
(match held with
| Heap.Number (number) -> (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 292) *)
(match (F64.to_u64_try (number)) with Ok value -> value | Error _ -> (Crash.crash "Instructions.held_place: a throw's line and column are whole numbers")))
| _ -> ((Crash.crash "Instructions.held_place: a finally holds a throw's line and column as numbers")))

let rethrown (machine : Machine.machine) : Machine.machine =
begin
let value = (Machine.value_at (machine) (1)) in
let site = (let evaluated_1 = (held_place ((Machine.value_at (machine) (3)))) in
let evaluated_2 = (held_place ((Machine.value_at (machine) (2)))) in
({ line = evaluated_1; column = evaluated_2 } : Lexer.source_position)) in
({ ((Machine.dropped (machine) (3))) with status = Machine.Thrown (({ value = value; site = site } : Value_rules.throw)) } : Machine.machine)
end

let items_destructured (machine : Machine.machine) (origin : Value_rules.origin) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 302) *)
at : Lexer.source_position) : Machine.machine =
begin
let given = (Machine.value_at (machine) (1)) in
let is_array = (match given with
| Heap.Reference (id) -> ((Value_rules.is_array_cell ((machine : Machine.machine).cells) (id)))
| _ -> (false)) in
(if is_array then (begin
machine
end)
else (begin
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
let ({ machine = rules; values = values; _ } : Collection_rules.iterated) = (Collection_rules.iterated ((Machine.shell (cells) (rest))) (given)) in
let back = (Machine.with_rules (rest) (rules)) in
(match values with
| Some (items) -> (begin
let ({ machine = made; id = id; _ } : Machine.placed) = (Machine.placed (back) (Heap.Array (items))) in
(Machine.replaced (made) (1) (Heap.Reference (id)))
end)
| None -> (begin
let ({ cells = held; machine = waiting; _ } : Machine.lent) = (Machine.lent (back)) in
let failed = (Value_rules.with_not_iterable ((Machine.shell (held) (waiting))) (given) (origin) (at)) in
(Machine.with_got (waiting) (({ machine = failed; value = Heap.Undefined } : Value_rules.got)) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 322) *)
(U64.minus ((waiting : Machine.machine).top) (1))))
end))
end))
end

let reference_id (value : Heap.value) : int =
(match value with
| Heap.Reference (id) -> (id)
| _ -> ((Crash.crash "Instructions.reference_id: the compiler puts the array or object being built beneath its parts")))

let items_from (machine : Machine.machine) (position : int) : Machine.machine =
begin
let id = (reference_id ((Machine.value_at (machine) (1)))) in
let left = (Rlist.drop_first ((Value_rules.items_of ((machine : Machine.machine).cells) (id))) (position)) in
let ({ machine = made; id = rest_id; _ } : Machine.placed) = (Machine.placed (machine) (Heap.Array (left))) in
(Machine.replaced (made) (1) (Heap.Reference (rest_id)))
end

let destructurable_checked (machine : Machine.machine) (({ properties = properties; origin = origin; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 337) *)
at; _ } : destructurable_checked_argument) : destructurable_checked_argument) : Machine.machine =
begin
let given = (Machine.value_at (machine) (1)) in
(if (Value_rules.is_nullish (given)) then (begin
(Machine.with_error (machine) (Heap.Type_error) ((Value_rules.destructure_message (given) (properties) (origin))) (at))
end)
else (begin
machine
end))
end

let properties_left (machine : Machine.machine) (keys : Rstr.t Rlist.t) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 347) *)
at : Lexer.source_position) : Machine.machine =
(match (Value_rules.properties_left ((machine : Machine.machine).cells) ((Machine.value_at (machine) (1))) (keys)) with
| Ok (left) -> (begin
let ({ machine = made; id = id; _ } : Machine.placed) = (Machine.placed (machine) (Heap.Object (left))) in
(Machine.replaced (made) (1) (Heap.Reference (id)))
end)
| Error (Inspect.Unsupported (why)) -> ((Machine.with_fault (machine) (((why) ^ ((Value_rules.line_note (at))))))))

let local_appended (machine : Machine.machine) (slot : int) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 364) *)
at : Lexer.source_position) : Machine.machine =
begin
let piece = (Machine.value_at (machine) (1)) in
(match (Machine.slot_value (machine) (slot)) with
| Heap.Text (_) -> ((match (Value_rules.added_text ((machine : Machine.machine).cells) (piece)) with
| Ok (tail) -> (begin
let taken = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 369) *)
(match (Rlist.replace ((machine : Machine.machine).stack) ((U64.plus ((machine : Machine.machine).base) (slot))) (Heap.Null)) with Ok value -> value | Error _ -> (Crash.crash "Instructions.local_appended: a slot of the frame")) in
let grown = (match (taken : _ Rlist.replaced).prev with
| Heap.Text (text) -> (
(* port-suspect 3 quadratic-string-build: a Str taken out of a list and grown, copied whole here (Heap.Value's Text payload; the builder rule takes record fields only) (Roc line 371) *)
(Rstr.concat ((Text_value.to_string (text))) (tail)))
| _ -> ((Crash.crash "Instructions.local_appended: the slot held text a moment ago"))) in
let written = ({ (machine) with stack = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 374) *)
(match (Rlist.set ((taken : _ Rlist.replaced).list) ((U64.plus ((machine : Machine.machine).base) (slot))) (Heap.Text ((Text_value.of_string (grown))))) with Ok value -> value | Error _ -> (Crash.crash "Instructions.local_appended: a slot of the frame")) } : Machine.machine) in
(Machine.replaced (written) (1) ((Machine.slot_value (written) (slot))))
end)
| Error (Inspect.Unsupported (why)) -> ((Machine.with_fault (machine) (((why) ^ ((Value_rules.line_note (at)))))))))
| old -> (begin
let added = (binary ((Machine.pushed ((Machine.replaced (machine) (1) (old))) (piece))) (Ast.Add) (at)) in
(if (Machine.is_running (added)) then (begin
(Machine.with_slot (added) (slot) ((Machine.value_at (added) (1))))
end)
else (begin
added
end))
end))
end

let update_answer (({ delta = delta; fixity = fixity; at = _; _ } : Bytecode.update) : Bytecode.update) (old : float) : Heap.value =
(match fixity with
| Ast.Prefix -> (Heap.Number ((F64.plus (old) (delta))))
| Ast.Postfix -> (Heap.Number (old)))

let not_a_number_update (machine : Machine.machine) (current : Heap.value) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 401) *)
at : Lexer.source_position) : Machine.machine =
(Machine.with_fault (machine) ((let evaluated_1 = ((Value_rules.type_of ((machine : Machine.machine).cells) (current))) in
let evaluated_2 = ((Value_rules.line_note (at))) in
("unsupported: `++` or `--` on a " ^ evaluated_1 ^ evaluated_2))))

let local_updated (machine : Machine.machine) (slot : int) (step : Bytecode.update) : Machine.machine =
(match (Machine.slot_value (machine) (slot)) with
| Heap.Number (old) -> ((let evaluated_1 = (Machine.with_slot (machine) (slot) (Heap.Number ((F64.plus (old) ((step : Bytecode.update).delta))))) in
let evaluated_2 = (update_answer (step) (old)) in
(Machine.pushed (evaluated_1) (evaluated_2))))
| current -> ((not_a_number_update (machine) (current) ((step : Bytecode.update).at))))

let boxed_updated (machine : Machine.machine) (({ slot = slot; name = name; kind = kind; step = step; _ } : boxed_updated_argument) : boxed_updated_argument) : Machine.machine =
begin
let box = (Machine.box_of (machine) (slot)) in
(match (Machine.box_content (machine) (box)) with
| None -> ((Machine.with_error (machine) (Heap.Reference_error) ((Value_rules.unready_message (name))) ((step : Bytecode.update).at)))
| Some (Heap.Number (old)) -> ((match kind with
| Bytecode.Fixed -> ((Machine.with_error (machine) (Heap.Type_error) ("Assignment to constant variable.") ((step : Bytecode.update).at)))
| Bytecode.Mutable -> ((let evaluated_1 = (Machine.with_box (machine) (box) (Heap.Number ((F64.plus (old) ((step : Bytecode.update).delta))))) in
let evaluated_2 = (update_answer (step) (old)) in
(Machine.pushed (evaluated_1) (evaluated_2))))
| Bytecode.Self_name -> ((Crash.crash "Instructions: Compile refuses every write to a SelfName"))))
| Some (current) -> ((not_a_number_update (machine) (current) ((step : Bytecode.update).at))))
end

let fixed_updated (machine : Machine.machine) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 435) *)
at : Lexer.source_position) : Machine.machine =
(match (Machine.value_at (machine) (1)) with
| Heap.Number (_) -> ((Machine.with_error (machine) (Heap.Type_error) ("Assignment to constant variable.") (at)))
| current -> ((not_a_number_update (machine) (current) (at))))

let own_property (properties : Heap.property Rlist.t) (key : Rstr.t) : own_property_result =
(match (Rlist.find_first (properties) ((fun property ->
(Rstr.is_eq ((property : Heap.property).key) (key))))) with
| Ok (property) -> (Some ((property : Heap.property).value))
| Error (No_match) -> ((None : own_property_result)))

let property_read (machine : Machine.machine) (key : Rstr.t) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 562) *)
at : Lexer.source_position) : Machine.machine =
begin
let holder = (Machine.value_at (machine) (1)) in
let found = (match holder with
| Heap.Reference (id) -> ((match (Heap.cell_at ((machine : Machine.machine).cells) (id)) with
| (Heap.Object (properties) | Heap.Namespace (_, properties)) -> ((own_property (properties) (key)))
| Heap.Instance (
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 570) *)
class_, properties) -> (begin
let read = ({ class_ = class_; properties = properties; key = key } : Heap.instance_read) in
(match (Heap.instance_property ((machine : Machine.machine).cells) (read)) with
| Ok (value) -> (Some (value))
| Error (Heap.Missing) -> ((None : own_property_result)))
end)
| Heap.Array (items) when (Rstr.is_eq (key) ("length")) -> (Some (Heap.Number ((U64.to_f64 ((Rlist.len (items)))))))
| _ -> ((None : own_property_result))))
| _ -> ((None : own_property_result))) in
(match found with
| Some (value) -> ((Machine.replaced (machine) (1) (value)))
| None -> (begin
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
(let evaluated_2 = (Value_rules.property ((Machine.shell (cells) (rest))) (holder) (key) (at)) in
let evaluated_3 = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 586) *)
(U64.minus ((rest : Machine.machine).top) (1)) in
(Machine.with_got (rest) (evaluated_2) (evaluated_3)))
end))
end

let stored (machine : Machine.machine) ~key:(key) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 623) *)
at) : Machine.machine =
begin
let holder = (Machine.value_at (machine) (2)) in
let value = (Machine.value_at (machine) (1)) in
let place = (match holder with
| Heap.Reference (id) -> ((match (Value_rules.kind_of ((machine : Machine.machine).cells) (id)) with
| Value_rules.Object_kind -> ((match key with
| Heap.Text (text) -> (Property (id, (Text_value.to_string (text))))
| _ -> ((Elsewhere : stored_elsewhere_item_property))))
| Value_rules.Array_kind (length) -> ((match (Value_rules.index_of (key)) with
| Ok (position) when (U64.is_lte (position) (length)) -> (Item (id, position))
| _ -> ((Elsewhere : stored_elsewhere_item_property))))
| _ -> ((Elsewhere : stored_elsewhere_item_property))))
| _ -> ((Elsewhere : stored_elsewhere_item_property))) in
(match place with
| Property (id, text) -> ((Machine.replaced (({ (machine) with cells = (Heap.with_property ((machine : Machine.machine).cells) (id) (text) (value)) } : Machine.machine)) (2) (value)))
| Item (id, position) -> ((Machine.replaced (({ (machine) with cells = (Heap.with_item ((machine : Machine.machine).cells) (id) (position) (value)) } : Machine.machine)) (2) (value)))
| Elsewhere -> (begin
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
(let evaluated_2 = (Value_rules.with_stored ((Machine.shell (cells) (rest))) (holder) (key) (value) (at)) in
let evaluated_3 = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 645) *)
(U64.minus ((rest : Machine.machine).top) (2)) in
(Machine.with_got (rest) (evaluated_2) (evaluated_3)))
end))
end

let property_updated (machine : Machine.machine) (key : Rstr.t) (step : Bytecode.update) : Machine.machine =
begin
let holder = (Machine.value_at (machine) (1)) in
let read = (property_read (machine) (key) ((step : Bytecode.update).at)) in
(if (not ((Machine.is_running (read)))) then (begin
read
end)
else (begin
(match (Machine.value_at (read) (1)) with
| Heap.Number (old) -> (begin
let back = (Machine.pushed ((Machine.dropped (read) (1))) (holder)) in
let written = (stored ((Machine.pushed (back) (Heap.Number ((F64.plus (old) ((step : Bytecode.update).delta)))))) ~key:(Heap.Text ((Text_value.of_string (key)))) ~at:((step : Bytecode.update).at)) in
(if (Machine.is_running (written)) then (begin
(Machine.replaced (written) (1) ((update_answer (step) (old))))
end)
else (begin
written
end))
end)
| current -> ((not_a_number_update (read) (current) ((step : Bytecode.update).at))))
end))
end

let index_read (machine : Machine.machine) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 600) *)
at : Lexer.source_position) : Machine.machine =
begin
let holder = (Machine.value_at (machine) (2)) in
let key = (Machine.value_at (machine) (1)) in
let found = (match (holder, (Value_rules.index_of (key))) with
| (Heap.Reference (id), Ok (position)) -> ((match (Heap.cell_at ((machine : Machine.machine).cells) (id)) with
| Heap.Array (items) -> (Some (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 605) *)
(match (Rlist.get (items) (position)) with Ok value -> value | Error _ -> Heap.Undefined)))
| _ -> ((None : own_property_result))))
| _ -> ((None : own_property_result))) in
(match found with
| Some (value) -> ((Machine.replaced (machine) (2) (value)))
| None -> (begin
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
(let evaluated_2 = (Value_rules.indexed_value ((Machine.shell (cells) (rest))) (holder) (key) (at)) in
let evaluated_3 = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 614) *)
(U64.minus ((rest : Machine.machine).top) (2)) in
(Machine.with_got (rest) (evaluated_2) (evaluated_3)))
end))
end

let index_written (machine : Machine.machine) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 654) *)
at : Lexer.source_position) : Machine.machine =
begin
let key = (Machine.value_at (machine) (2)) in
let value = (Machine.value_at (machine) (1)) in
(stored ((Machine.pushed ((Machine.dropped (machine) (2))) (value))) ~key:(key) ~at:(at))
end

let index_updated (machine : Machine.machine) (step : Bytecode.update) : Machine.machine =
begin
let holder = (Machine.value_at (machine) (2)) in
let key = (Machine.value_at (machine) (1)) in
let read = (index_read ((Machine.pushed ((Machine.pushed (machine) (holder))) (key))) ((step : Bytecode.update).at)) in
(if (not ((Machine.is_running (read)))) then (begin
read
end)
else (begin
(match (Machine.value_at (read) (1)) with
| Heap.Number (old) -> (begin
let written = (index_written ((Machine.replaced (read) (1) (Heap.Number ((F64.plus (old) ((step : Bytecode.update).delta)))))) ((step : Bytecode.update).at)) in
(if (Machine.is_running (written)) then (begin
(Machine.replaced (written) (1) ((update_answer (step) (old))))
end)
else (begin
written
end))
end)
| current -> ((not_a_number_update (read) (current) ((step : Bytecode.update).at))))
end))
end

let array_made (machine : Machine.machine) (count : int) : Machine.machine =
begin
let items = (Machine.arguments_of (machine) (count)) in
let ({ machine = made; id = id; _ } : Machine.placed) = (Machine.placed (machine) (Heap.Array (items))) in
(Machine.replaced (made) (count) (Heap.Reference (id)))
end

let item_appended (machine : Machine.machine) : Machine.machine =
begin
let id = (reference_id ((Machine.value_at (machine) (2)))) in
let item = (Machine.value_at (machine) (1)) in
(Machine.dropped (({ (machine) with cells = (Heap.with_items_pushed ((machine : Machine.machine).cells) (id) ((Rlist.of_list [ item ]))) } : Machine.machine)) (1))
end

let spread_appended (machine : Machine.machine) (source : Ast.expression) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 519) *)
at : Lexer.source_position) : Machine.machine =
begin
let id = (reference_id ((Machine.value_at (machine) (2)))) in
let given = (Machine.value_at (machine) (1)) in
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
let ({ machine = ruled; values = values; _ } : Collection_rules.iterated) = (Collection_rules.iterated ((Machine.shell (cells) (rest))) (given)) in
(match values with
| Some (items) -> ((Machine.dropped (({ (rest) with cells = (Heap.with_items_pushed ((ruled : Value_rules.machine).cells) (id) (items)); free = (ruled : Value_rules.machine).free } : Machine.machine)) (1)))
| None -> (begin
let failed = (Value_rules.with_not_iterable (ruled) (given) (Value_rules.Written (source)) (at)) in
(Machine.with_got (rest) (({ machine = failed; value = Heap.Undefined } : Value_rules.got)) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 528) *)
(U64.minus ((rest : Machine.machine).top) (1))))
end))
end

let field_set (machine : Machine.machine) (key : Rstr.t) : Machine.machine =
begin
let id = (reference_id ((Machine.value_at (machine) (2)))) in
let value = (Machine.value_at (machine) (1)) in
(Machine.dropped (({ (machine) with cells = (Heap.with_property ((machine : Machine.machine).cells) (id) (key) (value)) } : Machine.machine)) (1))
end

let fields_spread (machine : Machine.machine) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 541) *)
at : Lexer.source_position) : Machine.machine =
begin
let id = (reference_id ((Machine.value_at (machine) (2)))) in
let given = (Machine.value_at (machine) (1)) in
(match (Value_rules.spread_properties ((machine : Machine.machine).cells) (given)) with
| Ok (properties) -> (begin
let cells = ((machine : Machine.machine).cells) in
let cells = Rlist.fold_left (fun cells property ->
begin
let cells = (Heap.with_property (cells) (id) ((property : Heap.property).key) ((property : Heap.property).value)) in
cells
end) cells (properties) in
(Machine.dropped (({ (machine) with cells = cells } : Machine.machine)) (1))
end)
| Error (Inspect.Unsupported (why)) -> ((Machine.with_fault (machine) (((why) ^ ((Value_rules.line_note (at))))))))
end

let property_written (machine : Machine.machine) (key : Rstr.t) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 651) *)
at : Lexer.source_position) : Machine.machine =
(stored (machine) ~key:(Heap.Text ((Text_value.of_string (key)))) ~at:(at))

let closure_made (machine : Machine.machine) (({ code = code; captures = captures; definition = definition; _ } : closure_made_argument) : closure_made_argument) : Machine.machine =
begin
let boxes = (Rlist.map (captures) ((fun slot ->
(Machine.box_of (machine) (slot))))) in
let ({ machine = holding; id = environment; _ } : Machine.placed) = (Machine.placed (machine) ((Heap.Environment { code = code; boxes = boxes }))) in
(Machine.allocated (holding) ((Heap.Fun { fun_ = definition; scope = environment })))
end

let indexed_calling (machine : Machine.machine) (site : Bytecode.call_site) : calling =
(let evaluated_2 = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 696) *)
(U64.minus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 696) *)
(U64.minus ((machine : Machine.machine).top) ((site : Bytecode.call_site).count))) (2)) in
let evaluated_5 = Given ((Machine.value_at (machine) ((U64.plus ((site : Bytecode.call_site).count) (2))))) in
({ count = (site : Bytecode.call_site).count; result_at = evaluated_2; naming = Written ((site : Bytecode.call_site).callee); at = (site : Bytecode.call_site).at; receiving = evaluated_5 } : calling))

let stack_exceeded (machine : Machine.machine) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 704) *)
at : Lexer.source_position) : Machine.machine =
(Machine.with_error (machine) (Heap.Range_error) ("Maximum call stack size exceeded") (at))

let place_receiver (machine : Machine.machine) (calling : calling) : received =
(match (calling).receiving with
| Given (receiver) -> (begin
let callee_place = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 717) *)
(U64.minus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 717) *)
(U64.minus ((machine : Machine.machine).top) ((calling : calling).count))) (1)) in
let placed = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 718) *)
(match (Rlist.set ((machine : Machine.machine).stack) (callee_place) (receiver)) with Ok value -> value | Error _ -> (Crash.crash "Instructions: a callee")) in
({ machine = ({ (machine) with stack = placed } : Machine.machine); count = (U64.plus ((calling : calling).count) (1)) } : received)
end)
| Not_given -> (begin
let arguments = (Machine.arguments_of (machine) ((calling : calling).count)) in
let shifted = ((Machine.pushed ((Machine.dropped (machine) ((calling : calling).count))) (Heap.Undefined))) in
let shifted = Rlist.fold_left (fun shifted argument ->
begin
let shifted = (Machine.pushed (shifted) (argument)) in
shifted
end) shifted (arguments) in
({ machine = shifted; count = (U64.plus ((calling : calling).count) (1)) } : received)
end))

(* port-suspect 4 long-function: 49 lines (Roc line 780) *)

(* port-suspect 2 record-as-named-arguments: 2 callers, not all literals; reads every field; suggested: frame_filled machine ~code ~given ~boxes (Roc line 780) *)
let frame_filled (machine : Machine.machine) (({ code = code; given = given; boxes = boxes; _ } : frame_filled_argument) : frame_filled_argument) : Machine.machine =
begin
let machine' = ((match (code : Bytecode.code).arguments with
| Bytecode.Each (parameters) -> (begin
let taken = ref ((if (U64.is_gt (given) (parameters)) then (begin
(Machine.dropped (machine) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 784) *)
(U64.minus (given) (parameters))))
end)
else (begin
machine
end))) in
let count = ref ((U64.min (parameters) (given))) in
while (U64.is_lt (!count) ((code : Bytecode.code).frame_size)) do
begin
taken := (Machine.pushed (!taken) (Heap.Undefined));
count := (U64.plus (!count) (1));
()
end
done;
!taken
end)
| Bytecode.Packed (slot) -> (begin
let arguments = (Machine.arguments_of (machine) (given)) in
let ({ machine = packed; id = id; _ } : Machine.placed) = (Machine.placed ((Machine.dropped (machine) (given))) (Heap.Array (arguments))) in
let taken = ref (packed) in
let count = ref (0) in
while (U64.is_lt (!count) ((code : Bytecode.code).frame_size)) do
begin
taken := (Machine.pushed (!taken) (Heap.Undefined));
count := (U64.plus (!count) (1));
()
end
done;
(Machine.with_slot (!taken) (slot) (Heap.Reference (id)))
end))) in
let machine' = Rlist.fold_left (fun machine' entry ->
begin
let machine' = (match entry with
| Bytecode.Fresh_box (slot) -> ((box_made (machine') (slot)))
| Bytecode.Filled_box (slot) -> (begin
let ({ machine = made; id = id; _ } : Machine.placed) = (Machine.placed (machine') (Heap.Variable ((Machine.slot_value (machine') (slot))))) in
(Machine.with_slot (made) (slot) (Heap.Reference (id)))
end)
| Bytecode.Captured_box { slot = slot; capture = capture; _ } -> ((Machine.with_slot (machine') (slot) (Heap.Reference (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 823) *)
(match (Rlist.get (boxes) (capture)) with Ok value -> value | Error _ -> (Crash.crash "Instructions.frame_filled: an environment holds every box its code captures"))))))) in
machine'
end) machine' ((code : Bytecode.code).entry) in
machine'
end

let frames_with (frames : Machine.frame Rlist.t) (depth : int) (caller : Machine.frame) : Machine.frame Rlist.t =
(if (U64.is_lt (depth) ((Rlist.len (frames)))) then (begin

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 771) *)
(match (Rlist.set (frames) (depth) (caller)) with Ok value -> value | Error _ -> (Crash.crash "Instructions.frames_with: below the frames' end"))
end)
else (begin
(Rlist.append (frames) (caller))
end))

let closure_entered (program : Bytecode.program) (machine : Machine.machine) ~environment:(environment) ~calling:(calling) : Machine.machine =
begin
let ({ code = code; boxes = boxes; _ } : Heap.cell_environment) = (match (Heap.cell_at ((machine : Machine.machine).cells) (environment)) with
| Heap.Environment (held) -> (held)
| _ -> ((Crash.crash "Instructions.closure_entered: a VM closure's scope names its environment"))) in
let entered_code = (Machine.code_of (program) (code)) in
let ({ machine = given; count = count; _ } : received) = (if (((entered_code : Bytecode.code).form) = (Ast.Method)) then (begin
(place_receiver (machine) (calling))
end)
else (begin
({ machine = machine; count = (calling : calling).count } : received)
end)) in
(if (U64.is_gte ((given : Machine.machine).depth) (Value_rules.max_depth)) then (begin
(stack_exceeded (given) ((calling : calling).at))
end)
else (begin
let counted = (Machine.stepped (given)) in
let caller = ({ code = (counted : Machine.machine).code; pc = (counted : Machine.machine).pc; base = (counted : Machine.machine).base; result_at = (calling).result_at } : Machine.frame) in
let depth = (counted : Machine.machine).depth in
let base = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 750) *)
(U64.minus ((counted : Machine.machine).top) (count)) in
let inside = (let evaluated_2 = (frames_with ((counted : Machine.machine).frames) (depth) (caller)) in
let evaluated_3 = (U64.plus (depth) (1)) in
({ (counted) with frames = evaluated_2; depth = evaluated_3; code = code; pc = 0; base = base } : Machine.machine)) in
let filling = ({ code = entered_code; given = count; boxes = boxes } : frame_filled_argument) in
(frame_filled (inside) (filling))
end))
end

let returned (machine : Machine.machine) : Machine.machine =
(if (U64.is_eq ((machine : Machine.machine).depth) (0)) then (begin
({ (machine) with status = Machine.Finished } : Machine.machine)
end)
else (begin
let value = (Machine.value_at (machine) (1)) in
let caller = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 838) *)
(match (Rlist.get ((machine : Machine.machine).frames) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 839) *)
(U64.minus ((machine : Machine.machine).depth) (1)))) with Ok value -> value | Error _ -> (Crash.crash "Instructions.returned: a caller waits")) in
let back = (Machine.with_result (machine) ((caller : Machine.frame).result_at) (value)) in
({ (back) with depth = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 842) *)
(U64.minus ((back : Machine.machine).depth) (1)); code = (caller : Machine.frame).code; pc = (caller : Machine.frame).pc; base = (caller : Machine.frame).base } : Machine.machine)
end))

let thrown (machine : Machine.machine) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 846) *)
at : Lexer.source_position) : Machine.machine =
begin
let value = (Machine.value_at (machine) (1)) in
({ (machine) with status = Machine.Thrown (({ value = value; site = at } : Value_rules.throw)) } : Machine.machine)
end

let spread_unpacked (machine : Machine.machine) : received =
begin
let items = (match (Machine.value_at (machine) (1)) with
| Heap.Reference (id) -> ((match (Heap.cell_at ((machine : Machine.machine).cells) (id)) with
| Heap.Array (values) -> (values)
| _ -> ((Crash.crash "Instructions.spread_unpacked: the compiler builds spread arguments as an array"))))
| _ -> ((Crash.crash "Instructions.spread_unpacked: the compiler builds spread arguments as an array"))) in
let machine' = ((Machine.dropped (machine) (1))) in
let machine' = Rlist.fold_left (fun machine' item ->
begin
let machine' = (Machine.pushed (machine') (item)) in
machine'
end) machine' (items) in
({ machine = machine'; count = (Rlist.len (items)) } : received)
end

let method_looked_up (machine : Machine.machine) (name : Rstr.t) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 872) *)
at : Lexer.source_position) : Machine.machine =
begin
let receiver = (Machine.value_at (machine) (1)) in
let by_name = (match receiver with
| Heap.Reference (id) -> ((match (Value_rules.kind_of ((machine : Machine.machine).cells) (id)) with
| (Value_rules.Array_kind (_) | Value_rules.Map_kind | Value_rules.Set_kind) -> (true)
| _ -> (false)))
| Heap.Text (_) -> (true)
| _ -> (false)) in
(if by_name then (begin
(Machine.pushed (machine) (receiver))
end)
else (begin
(property_read ((Machine.pushed (machine) (receiver))) (name) (at))
end))
end

let constructed (machine : Machine.machine) ~count:(count) ~callee:(callee) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 890) *)
at) : Machine.machine =
begin
let maker = (Machine.value_at (machine) ((U64.plus (count) (1)))) in
let arguments = (Machine.arguments_of (machine) (count)) in
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
(let evaluated_2 = (Builtin_rules.constructed ((Machine.shell (cells) (rest))) (maker) (callee) (arguments) (at)) in
let evaluated_3 = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 894) *)
(U64.minus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 894) *)
(U64.minus ((rest : Machine.machine).top) (count))) (1)) in
(Machine.with_got (rest) (evaluated_2) (evaluated_3)))
end

let timer_set (machine : Machine.machine) ~repeats:(repeats) ~arguments:(arguments) ~calling:(calling) : Machine.machine =
begin
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
let asked = ({ repeats = repeats; arguments = arguments; at = (calling : calling).at; timer = ((rest : Machine.machine).events : Events.queue).made; clock = ((rest : Machine.machine).events : Events.queue).clock } : Events.timer_requested_argument) in
let ({ machine = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 905) *)
after; value = value; queued = queued; _ } : Events.timer_requested_result) = (Events.timer_requested ((Machine.shell (cells) (rest))) (asked)) in
let back = (match queued with
| Some (event) -> (({ (rest) with events = (Events.with_event ((rest : Machine.machine).events) (event)) } : Machine.machine))
| None -> (rest)) in
(Machine.with_got (back) (({ machine = after; value = value } : Value_rules.got)) ((calling).result_at))
end

let item_count (machine : Machine.machine) (id : int) : int =
(match (Value_rules.kind_of ((machine : Machine.machine).cells) (id)) with
| Value_rules.Array_kind (length) -> (length)
| _ -> ((Crash.crash "Instructions.item_count: asked only of an array")))

let item_at (machine : Machine.machine) (id : int) (position : int) : Heap.value =
(match (Heap.cell_at ((machine : Machine.machine).cells) (id)) with
| Heap.Array (items) -> (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 926) *)
(match (Rlist.get (items) (position)) with Ok value -> value | Error _ -> Heap.Undefined))
| _ -> ((Crash.crash "Instructions.item_at: asked only of an array")))

let not_iterable (machine : Machine.machine) (source : Ast.expression) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 952) *)
at : Lexer.source_position) : Machine.machine =
(Machine.with_error (machine) (Heap.Type_error) ((((Value_rules.source_text (source))) ^ " is not iterable")) (at))

let iteration_started (machine : Machine.machine) (source : Ast.expression) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 933) *)
at : Lexer.source_position) : Machine.machine =
begin
let given = (Machine.value_at (machine) (1)) in
(match given with
| Heap.Reference (id) -> ((match (Value_rules.kind_of ((machine : Machine.machine).cells) (id)) with
| (Value_rules.Array_kind (_) | Value_rules.Iterator_kind) -> (machine)
| Value_rules.Map_kind -> ((Machine.allocated ((Machine.dropped (machine) (1))) ((Heap.Iteration { source = id; view = (Heap.Entries : Heap.view); next = 0 }))))
| Value_rules.Set_kind -> ((Machine.allocated ((Machine.dropped (machine) (1))) ((Heap.Iteration { source = id; view = (Heap.Values : Heap.view); next = 0 }))))
| _ -> ((not_iterable (machine) (source) (at)))))
| Heap.Text (text) -> (begin
let characters = (Rlist.map ((Value_rules.characters ((Text_value.to_string (text))))) ((fun character ->
Heap.Text ((Text_value.of_string (character)))))) in
let ({ machine = made; id = id; _ } : Machine.placed) = (Machine.placed (machine) (Heap.Array (characters))) in
(Machine.replaced (made) (1) (Heap.Reference (id)))
end)
| _ -> ((not_iterable (machine) (source) (at))))
end

let walk_stepped (machine : Machine.machine) (id : int) (exit : int) : Machine.machine =
begin
let ({ source = source; view = view; next = next; _ } : Heap.iterator_place) = (Collection_rules.iteration_of ((machine : Machine.machine).cells) (id)) in
let place = (next) in
let step' = (Collection_rules.Skip) in
let rec loop_1 place step' =
(if ((step') = (Collection_rules.Skip)) then (begin
let ({ step = step; after = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 984) *)
after; _ } : Collection_rules.stepped) = (Collection_rules.step_at ((machine : Machine.machine).cells) (source) (view) (place)) in
let step' = step in
let place = after in
(loop_1 (place) (step'))
end)
else (let moved = ({ (machine) with cells = (Heap.with_iterator_at ((machine : Machine.machine).cells) (id) (place)) } : Machine.machine) in
(match step' with
| Collection_rules.Yield (value) -> ((Machine.pushed (moved) (value)))
| Collection_rules.Yield_pair (key, value) -> ((Machine.allocated (moved) (Heap.Array ((Rlist.of_list [ key; value ])))))
| (Collection_rules.Skip | Collection_rules.Ended) -> (({ (moved) with pc = (U64.plus ((moved : Machine.machine).pc) (exit)) } : Machine.machine)))))
in
loop_1 place step'
end

let iterated (machine : Machine.machine) (slot : int) (exit : int) : Machine.machine =
begin
let id = (reference_id ((Machine.slot_value (machine) (slot)))) in
(match (Value_rules.kind_of ((machine : Machine.machine).cells) (id)) with
| Value_rules.Iterator_kind -> ((walk_stepped (machine) (id) (exit)))
| _ -> (begin
let position = (match (Machine.slot_value (machine) ((U64.plus (slot) (1)))) with
| Heap.Number (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 966) *)
at) -> (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 966) *)
(match (F64.to_u64_try (at)) with Ok value -> value | Error _ -> (Crash.crash "Instructions.iterated: a `for ... of`'s place is a whole number")))
| _ -> ((Crash.crash "Instructions.iterated: a `for ... of`'s place is a number"))) in
(if (U64.is_lt (position) ((item_count (machine) (id)))) then (begin
(let evaluated_1 = (let evaluated_2 = (U64.plus (slot) (1)) in
let evaluated_3 = Heap.Number ((U64.to_f64 ((U64.plus (position) (1))))) in
(Machine.with_slot (machine) (evaluated_2) (evaluated_3))) in
let evaluated_2 = (item_at (machine) (id) (position)) in
(Machine.pushed (evaluated_1) (evaluated_2)))
end)
else (begin
({ (machine) with pc = (U64.plus ((machine : Machine.machine).pc) (exit)) } : Machine.machine)
end))
end))
end
