(* Cut over from the transpiler's output for js/roc/Vm.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type ending = Finished | Faulted of Rstr.t | Uncaught of Rstr.t

type settings_collecting = 
(* port-suspect 2 anonymous-union-type: named for the union in Settings's field collecting (Roc line 99) *)
Doubling | Every_allocation

type settings = { library : Ast.library; steps : int; effects : int; collecting : settings_collecting }

type limits = { steps : int; effects : int }

type session = { machine : Machine.machine; program : Bytecode.program }

type standing = Running | Faulted of Rstr.t | Uncaught of Rstr.t

type outcome = { ending : ending; steps : int; cells : int; live : int; collections : int }

type answered = { machine : Machine.machine; value : Heap.value }

type array_call = { id : int; name : Rstr.t; count : int; result_at : int; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 873) *)
at : Lexer.source_position }

type walk = For_each | Map | Filter | Some_method | Every | Find | Find_index | Flat_map

type v8_sort = { program : Bytecode.program; machine : Machine.machine; unsorted : Heap.value Rlist.t; compare : Heap.value; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1166) *)
at : Lexer.source_position }

type spread_called_argument = 
(* port-suspect 2 anonymous-record-type: named for the record spread_called! takes as argument (Roc line 484) *)
{ callee : Ast.expression; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 484) *)
at : Lexer.source_position }

type spread_method_called_argument = 
(* port-suspect 2 anonymous-record-type: named for the record spread_method_called! takes as argument (Roc line 497) *)
{ name : Rstr.t; callee : Ast.expression; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 497) *)
at : Lexer.source_position }

type method_called_argument = 
(* port-suspect 2 anonymous-record-type: named for the record method_called! takes as argument (Roc line 503) *)
{ name : Rstr.t; site : Bytecode.call_site }

type native_called_argument = 
(* port-suspect 2 anonymous-record-type: named for the record native_called! takes as argument (Roc line 547) *)
{ native : Heap.native; calling : Instructions.calling }

type emitted_argument = 
(* port-suspect 2 anonymous-record-type: named for the record emitted! takes as argument (Roc line 631) *)
{ effect_ : Canvas.effect_; result_at : int }

type closure_called_argument = 
(* port-suspect 2 anonymous-record-type: named for the record closure_called! takes as argument (Roc line 767) *)
{ environment : int; arguments : Heap.value Rlist.t; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 767) *)
at : Lexer.source_position }

type call_function_argument = 
(* port-suspect 2 anonymous-record-type: named for the record call_function! takes as argument (Roc line 796) *)
{ callee : Heap.value; arguments : Heap.value Rlist.t; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 796) *)
at : Lexer.source_position }

type array_from_argument = 
(* port-suspect 2 anonymous-record-type: named for the record array_from! takes as argument (Roc line 832) *)
{ arguments : Heap.value Rlist.t; calling : Instructions.calling }

type with_built_argument = 
(* port-suspect 2 anonymous-union-type: named for the union with_built takes as argument (Roc line 1016) *)
int option

type array_walk_back_argument = 
(* port-suspect 2 anonymous-union-type: named for the union array_walk_back! takes as argument (Roc line 1025) *)
Find_last | Find_last_index

type array_reduce_argument = 
(* port-suspect 2 anonymous-union-type: named for the union array_reduce! takes as argument (Roc line 1062) *)
Forward | Backward

type sort_as_v8_result = 
(* port-suspect 2 anonymous-record-type: named for the record sort_as_v8! takes as result (Roc line 1190) *)
{ machine : Machine.machine; values : Heap.value Rlist.t }

type merge_sorted_argument = 
(* port-suspect 2 anonymous-record-type: named for the record merge_sorted! takes as argument (Roc line 1285) *)
{ items : Heap.value Rlist.t; compare : Heap.value; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1285) *)
at : Lexer.source_position }

type ordering_of_result = 
(* port-suspect 2 anonymous-record-type: named for the record ordering_of! takes as result (Roc line 1336) *)
{ machine : Machine.machine; order : Inspect.properties_in_key_order_after_before_same }

type ordering_of_argument = 
(* port-suspect 2 anonymous-record-type: named for the record ordering_of! takes as argument (Roc line 1336) *)
{ compare : Heap.value; left : Heap.value; right : Heap.value; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1336) *)
at : Lexer.source_position }

type collection_walk_argument = 
(* port-suspect 2 anonymous-record-type: named for the record collection_walk! takes as argument (Roc line 1397) *)
{ id : int; count : int; result_at : int; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1397) *)
at : Lexer.source_position }

type first_frame_queued_frame_no_frame = 
(* port-suspect 2 anonymous-union-type: named for the union first_frame_queued builds (Roc line 281) *)
Heap.closure option

type called_closure_native_no_function = 
(* port-suspect 2 anonymous-union-type: named for the union called! builds (Roc line 446) *)
Closure of int | Native of Heap.native | No_function

type method_called_array_method_collection_method_held_text_method = 
(* port-suspect 2 anonymous-union-type: named for the union method_called! builds (Roc line 510) *)
Array_method of int | Collection_method of Collection_rules.collection_method_argument | Held | Text_method of Text_value.t

type array_walk_building_machine = 
(* port-suspect 2 anonymous-record-type: named for the record array_walk! builds (Roc line 919) *)
{ building : with_built_argument; machine : Machine.machine }

type array_reduce_accumulated_taken = 
(* port-suspect 2 anonymous-record-type: named for the record array_reduce! builds (Roc line 1067) *)
{ accumulated : Heap.value; taken : int }

let answer_dropped (machine : Machine.machine) : Machine.machine =
(if (Machine.is_running (machine)) then (begin
(Machine.dropped (machine) (1))
end)
else (begin
machine
end))

let budgeted_for (machine : Machine.machine) (budgeted : Machine.budgeted) : Machine.machine =
({ (machine) with budget = ({ ((machine : Machine.machine).budget) with budgeted = budgeted } : Machine.budget) } : Machine.machine)

let answered (machine : Machine.machine) : answered =
begin
let value = (Machine.value_at (machine) (1)) in
({ machine = (Machine.dropped (machine) (1)); value = value } : answered)
end

let emitted_effect (host : Canvas.host) (machine : Machine.machine) ~effect_:(
(* port-suspect 1 keyword-rename: effect is an OCaml keyword (Roc line 632) *)
effect_) ~result_at:(result_at) : Machine.machine =
begin
let budget = (machine : Machine.machine).budget in
(if (U64.is_gte ((machine : Machine.machine).effects) ((budget : Machine.budget).effect_limit)) then (begin
(Machine.with_fault (machine) ((((Machine.budgeted_text ((budget : Machine.budget).budgeted))) ^ " ran past its budget of " ^ ((U64.to_str ((budget : Machine.budget).effect_limit))) ^ " effects")))
end)
else (begin
let emit_effect = (host : Canvas.host).emit in
(emit_effect (effect_));
(Machine.with_result (({ (machine) with effects = (U64.plus ((machine : Machine.machine).effects) (1)) } : Machine.machine)) (result_at) (Heap.Undefined))
end))
end

let callback_of (machine : Machine.machine) (call : array_call) : Heap.value =
(if (U64.is_eq ((call : array_call).count) (0)) then (begin
Heap.Undefined
end)
else (begin
(Machine.value_at (machine) ((call : array_call).count))
end))

let sort_answer_unsupported : Rstr.t = (Rstr.concat ("unsupported: a `sort` whose function gives a value that is not a number,") (" a boolean, null or undefined"))

let most_short_sorted : int = 64

let map_shortened_unsupported : Rstr.t = (Rstr.concat ("unsupported: `map` over an array its function shortened,") (" which leaves holes in node"))

let with_built (machine : Machine.machine) (building : with_built_argument) (values : Heap.value Rlist.t) : Machine.machine =
(match building with
| Some (out) -> (({ (machine) with cells = (Heap.with_items_pushed ((machine : Machine.machine).cells) (out) (values)) } : Machine.machine))
| None -> ((Crash.crash "Vm.with_built: only map, filter and flatMap build an array")))

let max_callback_depth : int = 400

let rec call_function_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) ~callee:(callee) ~arguments:(arguments) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 797) *)
at) : Machine.machine =
begin
let result_at = (machine : Machine.machine).top in
let machine' = ((Machine.pushed (machine) (callee))) in
let machine' = Rlist.fold_left (fun machine' argument ->
begin
let machine' = (Machine.pushed (machine') (argument)) in
machine'
end) machine' (arguments) in
let floor = (U64.plus ((machine' : Machine.machine).depth) (1)) in
(if (U64.is_gte ((machine' : Machine.machine).depth) (max_callback_depth)) then (begin
(Instructions.stack_exceeded (machine') (at))
end)
else (begin
let calling = ({ count = (Rlist.len (arguments)); result_at = result_at; naming = Instructions.Shown; at = at; receiving = Instructions.Not_given } : Instructions.calling) in
let entered = (called_effect (host) (program) (machine') (calling)) in
(if (U64.is_gte ((entered : Machine.machine).depth) (floor)) then (begin
(loop_effect (host) (program) (entered) (floor))
end)
else (begin
entered
end))
end))
end

and called_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) (calling : Instructions.calling) : Machine.machine =
begin
let callee = (Machine.value_at (machine) ((U64.plus ((calling : Instructions.calling).count) (1)))) in
let target = (match callee with
| Heap.Reference (id) -> ((match (Heap.cell_at ((machine : Machine.machine).cells) (id)) with
| Heap.Fun (closure) -> (Closure ((closure : Heap.closure).scope))
| Heap.Builtin (native, _) -> (Native (native))
| _ -> (No_function)))
| _ -> (No_function)) in
(match target with
| Closure (environment) -> ((Instructions.closure_entered (program) (machine) ~environment:(environment) ~calling:(calling)))
| Native (native) -> ((native_called_effect (host) (program) (machine) ~native:(native) ~calling:(calling)))
| No_function -> ((match (Value_rules.builtin_constructor ((machine : Machine.machine).cells) (callee)) with
| Some (name) -> (begin
let note = (Value_rules.line_note ((calling : Instructions.calling).at)) in
(Machine.with_fault (machine) (("unsupported: calling the builtin `" ^ (name) ^ "`" ^ (note))))
end)
| None -> (begin
let shown = (match (calling : Instructions.calling).naming with
| Instructions.Written (written_callee) -> ((Value_rules.source_text (written_callee)))
| Instructions.Shown -> ((Value_rules.shown_value ((machine : Machine.machine).cells) (callee)))) in
(Machine.with_error (machine) (Heap.Type_error) (((shown) ^ " is not a function")) ((calling : Instructions.calling).at))
end))))
end

(* port-suspect 4 long-function: 80 lines (Roc line 548) *)
and native_called_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) ~native:(native) ~calling:(calling) : Machine.machine =
begin
let arguments = (Machine.arguments_of (machine) ((calling : Instructions.calling).count)) in

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 550) *)
let at = (calling : Instructions.calling).at in
(match native with
| Heap.Log -> ((match (Inspect.line_of ((machine : Machine.machine).cells) (arguments)) with
| Ok (line) -> ((emitted_effect (host) (machine) ~effect_:(Canvas.Log (line)) ~result_at:((calling : Instructions.calling).result_at)))
| Error (Run_status.Unsupported (why)) -> ((Machine.with_fault (machine) (((why) ^ ((Value_rules.line_note (at)))))))))
| Heap.Paint (paint) -> ((match (Canvas.effect_of (paint) (({ arguments = arguments; cells = (machine : Machine.machine).cells } : Canvas.given))) with
| Ok (
(* port-suspect 1 keyword-rename: effect is an OCaml keyword (Roc line 560) *)
effect_) -> ((emitted_effect (host) (machine) ~effect_:(effect_) ~result_at:((calling : Instructions.calling).result_at)))
| Error (Run_status.Unsupported (why)) -> ((Machine.with_fault (machine) (((why) ^ ((Value_rules.line_note (at)))))))))
| Heap.Move (move) -> ((match (Canvas.moved ((machine : Machine.machine).turtle) (({ move = move; arguments = arguments } : Canvas.moved_argument))) with
| Ok (({ turtle = turtle; drawn = drawn; _ } : Canvas.moved)) -> (begin
let moved = ({ (machine) with turtle = turtle } : Machine.machine) in
(match drawn with
| Some (
(* port-suspect 1 keyword-rename: effect is an OCaml keyword (Roc line 570) *)
effect_) -> ((emitted_effect (host) (moved) ~effect_:(effect_) ~result_at:((calling : Instructions.calling).result_at)))
| None -> ((Machine.with_result (moved) ((calling : Instructions.calling).result_at) (Heap.Undefined))))
end)
| Error (Run_status.Unsupported (why)) -> ((Machine.with_fault (machine) (((why) ^ ((Value_rules.line_note (at)))))))))
| Heap.Sense (Heap.Mouse_x) -> (begin
let pointer_effect = (host : Canvas.host).pointer in
(Machine.with_result (machine) ((calling : Instructions.calling).result_at) (Heap.Number ((pointer_effect (Canvas.X)))))
end)
| Heap.Sense (Heap.Mouse_y) -> (begin
let pointer_effect = (host : Canvas.host).pointer in
(Machine.with_result (machine) ((calling : Instructions.calling).result_at) (Heap.Number ((pointer_effect (Canvas.Y)))))
end)
| Heap.Sense (Heap.Key_is_down) -> ((match (Rlist.first (arguments)) with
| Ok (Heap.Text (key)) -> (begin
let key_effect = (host : Canvas.host).key in
let down = (match (key_effect ((Text_value.to_string (key)))) with
| Canvas.Down -> (true)
| Canvas.Up -> (false)) in
(Machine.with_result (machine) ((calling : Instructions.calling).result_at) (Heap.Boolean (down)))
end)
| _ -> ((Machine.with_fault (machine) (("unsupported: keyIsDown of anything but a key's name" ^ ((Value_rules.line_note (at)))))))))
| Heap.On_click -> ((match (Rlist.first (arguments)) with
| Ok (handler) when (Value_rules.is_callable ((machine : Machine.machine).cells) (handler)) -> (begin
let handled = (Events.with_click_handler ((machine : Machine.machine).events) (({ handler = handler; site = at } : Events.with_click_handler_argument))) in
(Machine.with_result (({ (machine) with events = handled } : Machine.machine)) ((calling : Instructions.calling).result_at) (Heap.Undefined))
end)
| _ -> ((Machine.with_fault (machine) (("unsupported: onClick of anything but a function" ^ ((Value_rules.line_note (at)))))))))
| Heap.On_collect -> ((match (Rlist.first (arguments)) with
| Ok (handler) when (Value_rules.is_callable ((machine : Machine.machine).cells) (handler)) -> (begin
let handled = (Events.with_collect_handler ((machine : Machine.machine).events) (({ handler = handler; site = at } : Events.with_click_handler_argument))) in
(Machine.with_result (({ (machine) with events = handled } : Machine.machine)) ((calling : Instructions.calling).result_at) (Heap.Undefined))
end)
| _ -> ((Machine.with_fault (machine) (("unsupported: onCollect of anything but a function" ^ ((Value_rules.line_note (at)))))))))
| Heap.Array_from when (Builtin_rules.is_mapped (arguments)) -> ((array_from_effect (host) (program) (machine) ~arguments:(arguments) ~calling:(calling)))
| Heap.Timing (Heap.Set_timeout) -> ((Instructions.timer_set (machine) ~repeats:((Events.Once : Events.timer_requested_repeats)) ~arguments:(arguments) ~calling:(calling)))
| Heap.Timing (Heap.Set_interval) -> ((Instructions.timer_set (machine) ~repeats:(Events.Repeating) ~arguments:(arguments) ~calling:(calling)))
| (Heap.Timing (Heap.Clear_timeout) | Heap.Timing (Heap.Clear_interval)) -> (begin
let cleared = (match (Events.timer_named ((machine : Machine.machine).cells) (arguments)) with
| Some (number) -> (({ (machine) with events = (Events.without_timer ((machine : Machine.machine).events) (number)) } : Machine.machine))
| None -> (machine)) in
(Machine.with_result (cleared) ((calling : Instructions.calling).result_at) (Heap.Undefined))
end)
| _ -> (begin
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
(Machine.with_got (rest) ((Builtin_rules.native_called ((Machine.shell (cells) (rest))) (native) (arguments) (at))) ((calling : Instructions.calling).result_at))
end))
end

and array_from_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) ~arguments:(arguments) ~calling:(calling) : Machine.machine =
begin
let mapper = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 834) *)
(match (Rlist.get (arguments) (1)) with Ok value -> value | Error _ -> Heap.Undefined) in
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
let ({ machine = rules; listed = listed; _ } : Builtin_rules.array_from_values_result) = (Builtin_rules.array_from_values ((Machine.shell (cells) (rest))) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 836) *)
(match (Rlist.first (arguments)) with Ok value -> value | Error _ -> Heap.Undefined))) in
let back = (Machine.with_rules (rest) (rules)) in
(match listed with
| Error (Run_status.Unsupported (why)) -> ((Machine.with_fault (back) (((why) ^ ((Value_rules.line_note ((calling : Instructions.calling).at)))))))
| Ok (values) -> (begin
let pinned = (Machine.allocated (back) (Heap.Array (values))) in
let ({ machine = building; id = out; _ } : Machine.placed) = (Machine.placed (pinned) (Heap.Array (Rlist.empty))) in
let machine' = ref ((Machine.pushed (building) (Heap.Reference (out)))) in
let i = ref (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 850) *)
0) in
Rlist.iter (values) (fun value ->
begin
(if (Machine.is_running (!machine')) then (begin
let ({ machine = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 853) *)
after; value = mapped; _ } : answered) = (answered ((call_function_effect (host) (program) (!machine') ~callee:(mapper) ~arguments:((Rlist.of_list [ value; Heap.Number (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 853) *)
(I64.to_f64 (!i))) ])) ~at:((calling : Instructions.calling).at)))) in
machine' := (if (Machine.is_running (after)) then (begin
({ (after) with cells = (Heap.with_items_pushed ((after : Machine.machine).cells) (out) ((Rlist.of_list [ mapped ]))) } : Machine.machine)
end)
else (begin
after
end));
()
end));
i := (I64.plus (!i) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 860) *)
1));
()
end);
(if (Machine.is_running (!machine')) then (begin
(Machine.with_result (!machine') ((calling : Instructions.calling).result_at) (Heap.Reference (out)))
end)
else (begin
!machine'
end))
end))
end

and loop_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) (floor : int) : Machine.machine =
begin
let machine' = ref (machine) in
let code = ref ((machine : Machine.machine).code) in
let ops = ref (((Machine.code_of (program) (!code)) : Bytecode.code).ops) in
while (((Machine.is_running (!machine'))) && ((U64.is_gte ((!machine' : Machine.machine).depth) (floor)))) do
begin
(if (Machine.is_collection_due (!machine')) then (begin

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 306) *)
let before = (Heap.in_use_count ((!machine' : Machine.machine).cells) ((!machine' : Machine.machine).free)) in
let ({ machine = swept; live = live; _ } : Machine.collected_result) = (Machine.collected (!machine')) in
let heard = ({ cells = (Rlist.len ((swept : Machine.machine).cells)); before = before; live = live } : Canvas.sweep) in
let told_effect = (host : Canvas.host).collected in
(told_effect (heard));
machine' := (Machine.with_collection_heard (swept) (heard));
()
end));
(if not (U64.is_eq ((!machine' : Machine.machine).code) (!code)) then (begin
code := (!machine' : Machine.machine).code;
ops := ((Machine.code_of (program) (!code)) : Bytecode.code).ops;
()
end));
let op = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 317) *)
(match (Rlist.get (!ops) ((!machine' : Machine.machine).pc)) with Ok value -> value | Error _ -> (Crash.crash "Vm.loop!: every code ends in a return or a finish")) in
machine' := (dispatch_effect (host) (program) (({ (!machine') with pc = (U64.plus ((!machine' : Machine.machine).pc) (1)) } : Machine.machine)) (op));
(match (!machine' : Machine.machine).status with
| Run_status.Thrown (boxed) -> (begin
machine' := (Instructions.caught (!machine') (boxed) (floor));
()
end)
| _ -> (()))
end
done;
!machine'
end

(* port-suspect 4 long-function: 97 lines (Roc line 330) *)
and dispatch_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) (op : Bytecode.op) : Machine.machine =
(match op with
| Bytecode.Push_number (number) -> ((Machine.pushed (machine) (Heap.Number (number))))
| Bytecode.Push_text (text) -> ((Machine.pushed (machine) (Heap.Text ((Text_value.of_string (text))))))
| Bytecode.Push_boolean (truth) -> ((Machine.pushed (machine) (Heap.Boolean (truth))))
| Bytecode.Push_null -> ((Machine.pushed (machine) (Heap.Null)))
| Bytecode.Push_undefined -> ((Machine.pushed (machine) (Heap.Undefined)))
| Bytecode.Pop -> ((Machine.dropped (machine) (1)))
| Bytecode.Duplicate -> ((Machine.pushed (machine) ((Machine.value_at (machine) (1)))))
| Bytecode.Duplicate_pair -> ((Machine.duplicated_pair (machine)))
| Bytecode.Nip -> ((Machine.nipped (machine)))
| Bytecode.Swap -> ((Machine.swapped (machine)))
| Bytecode.Rotate -> ((Machine.rotated (machine)))
| Bytecode.Load_local (slot) -> ((Machine.pushed (machine) ((Machine.slot_value (machine) (slot)))))
| Bytecode.Store_local (slot) -> ((Machine.with_slot (machine) (slot) ((Machine.value_at (machine) (1)))))
| Bytecode.Set_local (slot) -> ((Machine.local_set (machine) (slot)))
| Bytecode.Load_boxed (named) -> ((Instructions.boxed_loaded (machine) (named)))
| Bytecode.Peek_boxed (slot) -> ((Instructions.boxed_peeked (machine) (slot)))
| Bytecode.Store_boxed (assigned) -> ((Instructions.boxed_stored (machine) (assigned)))
| Bytecode.Set_boxed (slot) -> ((Instructions.boxed_set (machine) (slot)))
| Bytecode.New_box (slot) -> ((Instructions.box_made (machine) (slot)))
| Bytecode.Copy_box (slot) -> ((Instructions.box_copied (machine) (slot)))
| Bytecode.Load_builtin (index) -> ((Machine.pushed (machine) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 354) *)
(match (Rlist.get ((machine : Machine.machine).builtins) (index)) with Ok value -> value | Error _ -> (Crash.crash "Vm.dispatch!: Resolve places a builtin the library has")))))
| Bytecode.Missing_name { name = name; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 356) *)
at; _ } -> ((Instructions.missing_name (machine) (name) (at)))
| Bytecode.Throw_unready { name = name; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 357) *)
at; _ } -> ((Machine.with_error (machine) (Heap.Reference_error) ((Value_rules.unready_message (name))) (at)))
| Bytecode.Throw_constant (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 358) *)
at) -> ((Machine.with_error (machine) (Heap.Type_error) ("Assignment to constant variable.") (at)))
| Bytecode.Refuse (why) -> ((Machine.with_fault (machine) (why)))
| Bytecode.Append_local { slot = slot; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 365) *)
at; _ } -> ((Instructions.local_appended (machine) (slot) (at)))
| Bytecode.Update_local { slot = slot; step = step; _ } -> ((Instructions.local_updated (machine) (slot) (step)))
| Bytecode.Update_boxed (boxed) -> ((Instructions.boxed_updated (machine) (boxed)))
| Bytecode.Update_fixed (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 368) *)
at) -> ((Instructions.fixed_updated (machine) (at)))
| Bytecode.Update_property { key = key; step = step; _ } -> ((Instructions.property_updated (machine) (key) (step)))
| Bytecode.Update_index (step) -> ((Instructions.index_updated (machine) (step)))
| Bytecode.Unary (operator, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 371) *)
at) -> ((Instructions.unary (machine) (operator) (at)))
| Bytecode.Binary (operator, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 372) *)
at) -> ((Instructions.binary (machine) (operator) (at)))
| Bytecode.Template_part (piece, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 373) *)
at) -> ((Instructions.template_joined (machine) ~piece:(piece) ~at:(at)))
| Bytecode.Jump (count) -> (({ (machine) with pc = (U64.plus ((machine : Machine.machine).pc) (count)) } : Machine.machine))
| Bytecode.Loop (count) -> ((Machine.stepped (({ (machine) with pc = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 375) *)
(U64.minus ((machine : Machine.machine).pc) (count)) } : Machine.machine))))
| Bytecode.Jump_if_false (count) -> ((Instructions.jumped_if_false (machine) (count)))
| Bytecode.Skip_if_falsy (count) -> ((Instructions.skipped_if (machine) (count) (Instructions.Falsy)))
| Bytecode.Skip_if_truthy (count) -> ((Instructions.skipped_if (machine) (count) (Instructions.Truthy)))
| Bytecode.Skip_if_defined (count) -> ((Instructions.skipped_if (machine) (count) (Instructions.Defined)))
| Bytecode.Skip_if_not_undefined (count) -> ((Instructions.skipped_if (machine) (count) (Instructions.Not_undefined)))
| Bytecode.Jump_if_same (count) -> ((Instructions.jumped_if_same (machine) (count)))
| Bytecode.Short_if_nullish (count) -> ((Instructions.shorted_if_nullish (machine) (count)))
| Bytecode.Make_array { count = count; at = _; _ } -> ((Instructions.array_made (machine) (count)))
| Bytecode.New_array -> ((Machine.allocated (machine) (Heap.Array (Rlist.empty))))
| Bytecode.Append_item -> ((Instructions.item_appended (machine)))
| Bytecode.Append_spread { source = source; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 386) *)
at; _ } -> ((Instructions.spread_appended (machine) (source) (at)))
| Bytecode.New_object -> ((Machine.allocated (machine) (Heap.Object (Rlist.empty))))
| Bytecode.New_instance (classes) -> ((match (Machine.value_at (machine) (1)) with
| Heap.Reference (methods) -> (begin

(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 390) *)
let class_ = ({ names = classes; methods = methods } : Heap.class_) in
(Machine.allocated ((Machine.dropped (machine) (1))) (Heap.Instance (class_, Rlist.empty)))
end)
| _ -> ((Crash.crash "Vm.step: a class's table is an object (ClassDesugaring's `#methods`)"))))
| Bytecode.Instance_of (name) -> ((Instructions.instance_tested (machine) (name)))
| Bytecode.Set_field (key) -> ((Instructions.field_set (machine) (key)))
| Bytecode.Spread_fields (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 397) *)
at) -> ((Instructions.fields_spread (machine) (at)))
| Bytecode.Get_property (key, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 398) *)
at) -> ((Instructions.property_read (machine) (key) (at)))
| Bytecode.Get_index (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 399) *)
at) -> ((Instructions.index_read (machine) (at)))
| Bytecode.Set_property (key, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 400) *)
at) -> ((Instructions.property_written (machine) (key) (at)))
| Bytecode.Set_index (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 401) *)
at) -> ((Instructions.index_written (machine) (at)))
| Bytecode.Make_closure (made) -> ((Instructions.closure_made (machine) (made)))
| Bytecode.Call (site) -> ((plain_called_effect (host) (program) (machine) (site)))
| Bytecode.Call_spread { callee = callee; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 404) *)
at; _ } -> ((spread_called_effect (host) (program) (machine) ~callee:(callee) ~at:(at)))
| Bytecode.Method_lookup (name, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 405) *)
at) -> ((Instructions.method_looked_up (machine) (name) (at)))
| Bytecode.Call_method { name = name; site = site; _ } -> ((method_called_effect (host) (program) (machine) ~name:(name) ~site:(site)))
| Bytecode.Call_indexed (site) -> (begin
let calling = (Instructions.indexed_calling (machine) (site)) in
(called_effect (host) (program) (machine) (calling))
end)
| Bytecode.Call_method_spread { name = name; callee = callee; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 411) *)
at; _ } -> ((spread_method_called_effect (host) (program) (machine) ~name:(name) ~callee:(callee) ~at:(at)))
| Bytecode.Construct { count = count; callee = callee; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 412) *)
at; _ } -> ((Instructions.constructed (machine) ~count:(count) ~callee:(callee) ~at:(at)))
| Bytecode.Iter_start { source = source; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 413) *)
at; _ } -> ((Instructions.iteration_started (machine) (source) (at)))
| Bytecode.Iter_next { slot = slot; exit = exit; _ } -> ((Instructions.iterated (machine) (slot) (exit)))
| Bytecode.Destructure_items { origin = origin; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 415) *)
at; _ } -> ((Instructions.items_destructured (machine) (origin) (at)))
| Bytecode.Item_of (position) -> ((Machine.replaced (machine) (1) ((Instructions.item_at (machine) ((Instructions.reference_id ((Machine.value_at (machine) (1))))) (position)))))
| Bytecode.Items_from (position) -> ((Instructions.items_from (machine) (position)))
| Bytecode.Check_destructurable (checked) -> ((Instructions.destructurable_checked (machine) (checked)))
| Bytecode.Properties_left { keys = keys; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 419) *)
at; _ } -> ((Instructions.properties_left (machine) (keys) (at)))
| Bytecode.Enter_try { handler = handler; kind = kind; _ } -> ((Instructions.try_entered (machine) (handler) (kind)))
| Bytecode.Leave_try -> (({ (machine) with handler_count = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 421) *)
(U64.minus ((machine : Machine.machine).handler_count) (1)) } : Machine.machine))
| Bytecode.Rethrow -> ((Instructions.rethrown (machine)))
| Bytecode.Return -> ((Instructions.returned (machine)))
| Bytecode.Throw (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 424) *)
at) -> ((Instructions.thrown (machine) (at)))
| Bytecode.Finish -> (({ (machine) with status = Run_status.Finished } : Machine.machine)))

and method_called_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) ~name:(name) ~site:(site) : Machine.machine =
begin
let count = (site : Bytecode.call_site).count in
let result_at = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 506) *)
(U64.minus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 506) *)
(U64.minus ((machine : Machine.machine).top) (count))) (2)) in
let receiver = (Machine.value_at (machine) ((U64.plus (count) (2)))) in

(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 508) *)
let method_ = (match receiver with
| Heap.Reference (id) -> ((match (Value_rules.kind_of ((machine : Machine.machine).cells) (id)) with
| Value_rules.Array_kind (_) -> (Array_method (id))
| Value_rules.Map_kind -> ((Collection_method { id = id; collection = Value_rules.Is_map }))
| Value_rules.Set_kind -> ((Collection_method { id = id; collection = Value_rules.Is_set }))
| _ -> (Held)))
| Heap.Text (text) -> (Text_method (text))
| _ -> (Held)) in
(match method_ with
| Array_method (id) -> ((array_method_effect (host) (program) (machine) (({ id = id; name = name; count = count; result_at = result_at; at = (site : Bytecode.call_site).at } : array_call))))
| Text_method (text) -> (begin
let arguments = (Machine.arguments_of (machine) (count)) in
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
(Machine.with_got (rest) ((String_rules.text_method ((Machine.shell (cells) (rest))) (text) (name) (arguments) ((site : Bytecode.call_site).at))) (result_at))
end)
| Collection_method (place) when (Rstr.is_eq (name) ("forEach")) -> ((collection_walk_effect (host) (program) (machine) ~id:((place : Collection_rules.collection_method_argument).id) ~count:(count) ~result_at:(result_at) ~at:((site : Bytecode.call_site).at)))
| Collection_method (place) -> (begin
let arguments = (Machine.arguments_of (machine) (count)) in
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
(Machine.with_got (rest) ((Collection_rules.collection_method ((Machine.shell (cells) (rest))) (place) (name) (arguments) ((site : Bytecode.call_site).at))) (result_at))
end)
| Held -> (begin
let calling = ({ count = count; result_at = result_at; naming = Instructions.Written ((site : Bytecode.call_site).callee); at = (site : Bytecode.call_site).at; receiving = Instructions.Given (receiver) } : Instructions.calling) in
(called_effect (host) (program) (machine) (calling))
end))
end

and array_method_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) (call : array_call) : Machine.machine =
(match (call : array_call).name with
| "forEach" -> ((array_walk_effect (host) (program) (machine) (call) (For_each)))
| "map" -> ((array_walk_effect (host) (program) (machine) (call) (Map)))
| "filter" -> ((array_walk_effect (host) (program) (machine) (call) (Filter)))
| "some" -> ((array_walk_effect (host) (program) (machine) (call) (Some_method)))
| "every" -> ((array_walk_effect (host) (program) (machine) (call) (Every)))
| "find" -> ((array_walk_effect (host) (program) (machine) (call) (Find)))
| "findIndex" -> ((array_walk_effect (host) (program) (machine) (call) (Find_index)))
| "flatMap" -> ((array_walk_effect (host) (program) (machine) (call) (Flat_map)))
| "findLast" -> ((array_walk_back_effect (host) (program) (machine) (call) (Find_last)))
| "findLastIndex" -> ((array_walk_back_effect (host) (program) (machine) (call) (Find_last_index)))
| "reduce" -> ((array_reduce_effect (host) (program) (machine) (call) (Forward)))
| "reduceRight" -> ((array_reduce_effect (host) (program) (machine) (call) (Backward)))
| "sort" -> ((array_sort_effect (host) (program) (machine) (call)))
| _ -> (begin
let arguments = (Machine.arguments_of (machine) ((call : array_call).count)) in
let ({ cells = cells; machine = rest; _ } : Machine.lent) = (Machine.lent (machine)) in
(Machine.with_got (rest) ((Array_rules.array_method ((Machine.shell (cells) (rest))) ((call : array_call).id) ((call : array_call).name) (arguments) ((call : array_call).at))) ((call : array_call).result_at))
end))

(* port-suspect 4 long-function: 42 lines (Roc line 1063) *)
and array_reduce_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) (call : array_call) (direction : array_reduce_argument) : Machine.machine =
begin
let callback = (callback_of (machine) (call)) in
let count = (Instructions.item_count (machine) ((call : array_call).id)) in
let start = (if (U64.is_gt ((call : array_call).count) (1)) then (begin
Some (({ accumulated = (Machine.value_at (machine) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 1067) *)
(U64.minus ((call : array_call).count) (1)))); taken = 0 } : array_reduce_accumulated_taken))
end)
else ((if (U64.is_eq (count) (0)) then (begin
None
end)
else (begin
let first = (match direction with
| Forward -> (0)
| Backward -> (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 1073) *)
(U64.minus (count) (1)))) in
Some (({ accumulated = (Instructions.item_at (machine) ((call : array_call).id) (first)); taken = 1 } : array_reduce_accumulated_taken))
end)))) in
(match start with
| None -> ((Machine.with_error (machine) (Heap.Type_error) ("Reduce of empty array with no initial value") ((call : array_call).at)))
| Some (({ accumulated = accumulated; taken = taken; _ } : array_reduce_accumulated_taken)) -> (begin
let machine' = ref (machine) in
let accumulated' = ref (accumulated) in
let done_ = (taken) in
let rec loop_1 done_ =
(if (((U64.is_lt (done_) (count))) && ((((Machine.is_running (!machine'))) && (((((direction) = (Backward))) || ((U64.is_lt (done_) ((Instructions.item_count (!machine') ((call : array_call).id)))))))))) then (begin
let position = (match direction with
| Forward -> (done_)
| Backward -> (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 1086) *)
(U64.minus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 1086) *)
(U64.minus (count) (1))) (done_)))) in
(if (U64.is_lt (position) ((Instructions.item_count (!machine') ((call : array_call).id)))) then (begin
let item = (Instructions.item_at (!machine') ((call : array_call).id) (position)) in
let ({ machine = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1091) *)
after; value = value; _ } : answered) = (answered ((call_function_effect (host) (program) (!machine') ~callee:(callback) ~arguments:((Rlist.of_list [ !accumulated'; item; Heap.Number ((U64.to_f64 (position))); Heap.Reference ((call : array_call).id) ])) ~at:((call : array_call).at)))) in
machine' := after;
accumulated' := value;
()
end));
let done_ = (U64.plus (done_) (1)) in
(loop_1 (done_))
end)
else ((if (Machine.is_running (!machine')) then (begin
(Machine.with_result (!machine') ((call : array_call).result_at) (!accumulated'))
end)
else (begin
!machine'
end))))
in
loop_1 done_
end))
end

(* port-suspect 4 long-function: 43 lines (Roc line 1111) *)
and array_sort_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) (call : array_call) : Machine.machine =
begin
let items = (match (Heap.cell_at ((machine : Machine.machine).cells) ((call : array_call).id)) with
| Heap.Array (values) -> (values)
| _ -> ((Crash.crash "Vm.array_sort!: asked only of an array"))) in
let compare = (callback_of (machine) (call)) in
let pinned = (Machine.allocated (machine) (Heap.Array (items))) in
let is_undefined = (fun value ->
(match value with
| Heap.Undefined -> (true)
| _ -> (false))) in
let defined = (Rlist.drop_if (items) (is_undefined)) in
let v8_sort = ({ program = program; machine = pinned; unsorted = defined; compare = compare; at = (call : array_call).at } : v8_sort) in
let ({ machine = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1134) *)
after; values = values; _ } : sort_as_v8_result) = (sort_as_v8_effect (host) (v8_sort)) in
let all = (values) in
let all = Rlist.fold_left (fun all _ ->
begin
let all = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1137) *)
(Rlist.append (all) (Heap.Undefined)) in
all
end) all ((Rlist.keep_if (items) (is_undefined))) in
(if (Machine.is_running (after)) then (begin
let now = (match (Heap.cell_at ((after : Machine.machine).cells) ((call : array_call).id)) with
| Heap.Array (left) -> (left)
| _ -> ((Crash.crash "Vm.array_sort!: an array stays an array"))) in
let written = (Rlist.concat (all) ((Rlist.drop_first (now) ((Rlist.len (all)))))) in
(Machine.with_result (({ (after) with cells = (Heap.with_items ((after : Machine.machine).cells) ((call : array_call).id) (written)) } : Machine.machine)) ((call : array_call).result_at) (Heap.Reference ((call : array_call).id)))
end)
else (begin
after
end))
end

(* port-suspect 4 long-function: 87 lines (Roc line 1191) *)

(* port-suspect 3 deep-nesting: blocks 6 deep (Roc line 1191) *)
and sort_as_v8_effect (host : Canvas.host) (({ program = program; machine = machine; unsorted = unsorted; compare = compare; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1191) *)
at; _ } : v8_sort) : v8_sort) : sort_as_v8_result =
begin
let count = (Rlist.len (unsorted)) in
let compared_effect = (fun 
(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 1193) *)
before left right ->
(ordering_of_effect (host) (program) (before) ~compare:(compare) ~left:(left) ~right:(right) ~at:(at))) in
(if (U64.is_lt (count) (2)) then (begin
({ machine = machine; values = unsorted } : sort_as_v8_result)
end)
else (begin
let second = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1203) *)
(match (Rlist.get (unsorted) (1)) with Ok value -> value | Error _ -> (Crash.crash "Vm.sort_as_v8!: two items at least")) in
let first = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1204) *)
(match (Rlist.get (unsorted) (0)) with Ok value -> value | Error _ -> (Crash.crash "Vm.sort_as_v8!: two items at least")) in
let ({ machine = started; order = opening; _ } : ordering_of_result) = (compared_effect (machine) (second) (first)) in
let descending = ((opening) = (Inspect.Before)) in
let machine' = ref (started) in
let run = ref (2) in
let going = ref (true) in
while ((!going) && ((((U64.is_lt (!run) (count))) && ((Machine.is_running (!machine')))))) do
begin
let later = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1211) *)
(match (Rlist.get (unsorted) (!run)) with Ok value -> value | Error _ -> (Crash.crash "Vm.sort_as_v8!: inside the run")) in
let earlier = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1212) *)
(match (Rlist.get (unsorted) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 1212) *)
(U64.minus (!run) (1)))) with Ok value -> value | Error _ -> (Crash.crash "Vm.sort_as_v8!: inside the run")) in
let ({ machine = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1213) *)
after; order = order; _ } : ordering_of_result) = (compared_effect (!machine') (later) (earlier)) in
machine' := after;
let ends = (if descending then (begin
((order) <> (Inspect.Before))
end)
else (begin
((order) = (Inspect.Before))
end)) in
(if ends then (begin
going := false;
()
end)
else (begin
run := ((!run) + (1));
()
end))
end
done;
let work = ref (unsorted) in
(if descending then (begin
let reversed = ref (Rlist.empty) in
let back = ref (!run) in
while (U64.is_gt (!back) (0)) do
begin
back := 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 1231) *)
(U64.minus (!back) (1));
let back_item = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1232) *)
(match (Rlist.get (unsorted) (!back)) with Ok value -> value | Error _ -> (Crash.crash "Vm.sort_as_v8!: inside the run")) in
reversed := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1233) *)
(Rlist.append (!reversed) (back_item));
()
end
done;
work := (Rlist.concat (!reversed) ((Rlist.drop_first (unsorted) (!run))));
()
end));
(if (U64.is_gte (count) (most_short_sorted)) then (begin
(if (((U64.is_lt (!run) (count))) && ((Machine.is_running (!machine')))) then (begin
(merge_sorted_effect (host) (program) (!machine') ~items:(!work) ~compare:(compare) ~at:(at))
end)
else (begin
({ machine = !machine'; values = !work } : sort_as_v8_result)
end))
end)
else (begin
let start = (!run) in
let rec loop_1 start =
(if (((U64.is_lt (start) (count))) && ((Machine.is_running (!machine')))) then (begin
let pivot = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1251) *)
(match (Rlist.get (!work) (start)) with Ok value -> value | Error _ -> (Crash.crash "Vm.sort_as_v8!: an item after the run")) in
let left' = ref (0) in
let right' = ref (start) in
while (((U64.is_lt (!left') (!right'))) && ((Machine.is_running (!machine')))) do
begin
let middle = (U64.plus (!left') ((U64.div_trunc_by (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 1255) *)
(U64.minus (!right') (!left'))) (2)))) in
let met = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1256) *)
(match (Rlist.get (!work) (middle)) with Ok value -> value | Error _ -> (Crash.crash "Vm.sort_as_v8!: inside the sorted part")) in
let ({ machine = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1257) *)
after; order = order; _ } : ordering_of_result) = (compared_effect (!machine') (pivot) (met)) in
machine' := after;
(if ((order) = (Inspect.Before)) then (begin
right' := middle;
()
end)
else (begin
left' := (U64.plus (middle) (1));
()
end))
end
done;
let placed = (let evaluated_1 = (Rlist.sublist (!work) ~start:(0) ~len:(!left')) in
let evaluated_3 = (Rlist.sublist (!work) ~start:(!left') ~len:(
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 1268) *)
(U64.minus (start) (!left')))) in
let evaluated_4 = (Rlist.drop_first (!work) ((U64.plus (start) (1)))) in
(Rlist.of_list [ evaluated_1; (Rlist.of_list [ pivot ]); evaluated_3; evaluated_4 ])) in
work := (Rlist.join (placed));
let start = (U64.plus (start) (1)) in
(loop_1 (start))
end)
else (({ machine = !machine'; values = !work } : sort_as_v8_result)))
in
loop_1 start
end))
end))
end

and merge_sorted_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) ~items:(items) ~compare:(compare) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1286) *)
at) : sort_as_v8_result =
begin
let count = (Rlist.len (items)) in
(if (U64.is_lte (count) (1)) then (begin
({ machine = machine; values = items } : sort_as_v8_result)
end)
else (begin
let half = (U64.div_trunc_by (count) (2)) in
let ({ machine = first; values = lower; _ } : sort_as_v8_result) = (merge_sorted_effect (host) (program) (machine) ~items:((Rlist.sublist (items) ~start:(0) ~len:(half))) ~compare:(compare) ~at:(at)) in
let ({ machine = second; values = upper; _ } : sort_as_v8_result) = (merge_sorted_effect (host) (program) (first) ~items:((Rlist.drop_first (items) (half))) ~compare:(compare) ~at:(at)) in
let machine' = ref (second) in
let out = ref (Rlist.empty) in
let i = ref (0) in
let j = ref (0) in
while (((U64.is_lt (!i) ((Rlist.len (lower))))) || ((U64.is_lt (!j) ((Rlist.len (upper)))))) do
begin
let take_left = (if (U64.is_gte (!i) ((Rlist.len (lower)))) then (begin
false
end)
else ((if (U64.is_gte (!j) ((Rlist.len (upper)))) then (begin
true
end)
else (begin
let left = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1304) *)
(match (Rlist.get (lower) (!i)) with Ok value -> value | Error _ -> (Crash.crash "Vm.merge_sorted!: inside the lower half")) in
let right = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1305) *)
(match (Rlist.get (upper) (!j)) with Ok value -> value | Error _ -> (Crash.crash "Vm.merge_sorted!: inside the upper half")) in
let ({ machine = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1306) *)
after; order = order; _ } : ordering_of_result) = (ordering_of_effect (host) (program) (!machine') ~compare:(compare) ~left:(right) ~right:(left) ~at:(at)) in
machine' := after;
((order) <> (Inspect.Before))
end)))) in
(if take_left then (begin
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1311) *)
(Rlist.append (!out) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1311) *)
(match (Rlist.get (lower) (!i)) with Ok value -> value | Error _ -> (Crash.crash "Vm.merge_sorted!: inside the lower half"))));
i := ((!i) + (1));
()
end)
else (begin
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1314) *)
(Rlist.append (!out) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1314) *)
(match (Rlist.get (upper) (!j)) with Ok value -> value | Error _ -> (Crash.crash "Vm.merge_sorted!: inside the upper half"))));
j := ((!j) + (1));
()
end))
end
done;
({ machine = !machine'; values = !out } : sort_as_v8_result)
end))
end

(* port-suspect 4 long-function: 56 lines (Roc line 1337) *)
and ordering_of_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) ~compare:(compare) ~left:(left) ~right:(right) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1337) *)
at) : ordering_of_result =
(match compare with
| Heap.Undefined -> (begin
let texts = (match (left, right) with
| (Heap.Undefined, Heap.Undefined) -> (Ok (Inspect.Same))
| (Heap.Undefined, _) -> (Ok (Inspect.After))
| (_, Heap.Undefined) -> (Ok (Inspect.Before))
(* Two texts compare in place: no flattening of either. *)
| (Heap.Text (x), Heap.Text (y)) -> (Ok ((Value_rules.ordering_of_sign ((Text_value.compare_bytes (x) (y))))))
| _ -> ((match (let evaluated_1 = (Value_rules.text_of ((machine : Machine.machine).cells) (left)) in
let evaluated_2 = (Value_rules.text_of ((machine : Machine.machine).cells) (right)) in
(evaluated_1, evaluated_2)) with
| (Ok (x), Ok (y)) -> (Ok ((Value_rules.ordering_of_sign ((Text_value.compare_bytes ((Text_value.of_string (x))) ((Text_value.of_string (y))))))))
| (Error (Run_status.Unsupported (why)), _) -> (Error (why))
| (_, Error (Run_status.Unsupported (why))) -> (Error (why))))) in
(match texts with
| Ok (order) -> (({ machine = machine; order = order } : ordering_of_result))
| Error (why) -> (({ machine = (if (Machine.is_running (machine)) then (begin
(Machine.with_fault (machine) (((why) ^ ((Value_rules.line_note (at))))))
end)
else (begin
machine
end)); order = Inspect.Same } : ordering_of_result)))
end)
| _ -> (begin
(if (not ((Machine.is_running (machine)))) then (begin
({ machine = machine; order = Inspect.Same } : ordering_of_result)
end)
else (begin
let ({ machine = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1367) *)
after; value = value; _ } : answered) = (answered ((call_function_effect (host) (program) (machine) ~callee:(compare) ~arguments:((Rlist.of_list [ left; right ])) ~at:(at)))) in
(match value with
| Heap.Number (x) -> ((if (F64.is_gt (x) (0.0)) then (begin
({ machine = after; order = Inspect.After } : ordering_of_result)
end)
else ((if (F64.is_lt (x) (0.0)) then (begin
({ machine = after; order = Inspect.Before } : ordering_of_result)
end)
else (begin
({ machine = after; order = Inspect.Same } : ordering_of_result)
end)))))
| Heap.Boolean (true) -> (({ machine = after; order = Inspect.After } : ordering_of_result))
| (Heap.Boolean (false) | Heap.Null | Heap.Undefined) -> (({ machine = after; order = Inspect.Same } : ordering_of_result))
| _ -> (({ machine = (if (Machine.is_running (after)) then (begin
let note = (Value_rules.line_note (at)) in
(Machine.with_fault (after) (((sort_answer_unsupported) ^ (note))))
end)
else (begin
after
end)); order = Inspect.Same } : ordering_of_result)))
end))
end))

(* port-suspect 4 long-function: 100 lines (Roc line 914) *)
and array_walk_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) (call : array_call) (walk : walk) : Machine.machine =
begin
let callback = (callback_of (machine) (call)) in
let count = (Instructions.item_count (machine) ((call : array_call).id)) in
let ({ machine = started; building = building; _ } : array_walk_building_machine) = (if ((((walk) = (Map))) || (((((walk) = (Filter))) || (((walk) = (Flat_map)))))) then (begin
let ({ machine = made; id = id; _ } : Machine.placed) = (Machine.placed (machine) (Heap.Array (Rlist.empty))) in
({ machine = (Machine.pushed (made) (Heap.Reference (id))); building = Some (id) } : array_walk_building_machine)
end)
else (begin
({ machine = machine; building = None } : array_walk_building_machine)
end)) in
let machine' = ref (started) in
let answer' = ref ((match walk with
| Some_method -> (Heap.Boolean (false))
| Every -> (Heap.Boolean (true))
| Find_index -> (Heap.Number (-1.0))
| _ -> (Heap.Undefined))) in
let i = (0) in
let going = ref (true) in
let reads_every_place = ((((walk) = (Find))) || (((walk) = (Find_index)))) in
let in_reach = (fun place now ->
begin
let still_there = (U64.is_lt (place) ((Instructions.item_count (now) ((call : array_call).id)))) in
(((U64.is_lt (place) (count))) && (((reads_every_place) || (still_there))))
end) in
let rec loop_1 i =
(if ((!going) && ((in_reach (i) (!machine')))) then (begin
let item = (Instructions.item_at (!machine') ((call : array_call).id) (i)) in
let ({ machine = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 943) *)
after; value = value; _ } : answered) = (answered ((let evaluated_3 = (Machine.pushed (!machine') (item)) in
let evaluated_5 = (Rlist.of_list [ item; Heap.Number ((U64.to_f64 (i))); Heap.Reference ((call : array_call).id) ]) in
(call_function_effect (host) (program) (evaluated_3) ~callee:(callback) ~arguments:(evaluated_5) ~at:((call : array_call).at))))) in
(if (not ((Machine.is_running (after)))) then (begin
machine' := after;
going := false;
()
end)
else (begin
machine' := (Machine.dropped (after) (1));
(match walk with
| For_each -> (())
| Map -> (begin
machine' := (with_built (!machine') (building) ((Rlist.of_list [ value ])));
()
end)
| Filter -> (begin
(if (Value_rules.is_truthy (value)) then (begin
machine' := (with_built (!machine') (building) ((Rlist.of_list [ item ])));
()
end))
end)
| Some_method -> (begin
(if (Value_rules.is_truthy (value)) then (begin
answer' := Heap.Boolean (true);
going := false;
()
end))
end)
| Every -> (begin
(if (not ((Value_rules.is_truthy (value)))) then (begin
answer' := Heap.Boolean (false);
going := false;
()
end))
end)
| Find -> (begin
(if (Value_rules.is_truthy (value)) then (begin
answer' := item;
going := false;
()
end))
end)
| Find_index -> (begin
(if (Value_rules.is_truthy (value)) then (begin
answer' := Heap.Number ((U64.to_f64 (i)));
going := false;
()
end))
end)
| Flat_map -> (begin
let more = (match value with
| Heap.Reference (made) -> ((match (Heap.cell_at ((!machine' : Machine.machine).cells) (made)) with
| Heap.Array (items) -> (items)
| _ -> ((Rlist.of_list [ value ]))))
| _ -> ((Rlist.of_list [ value ]))) in
machine' := (with_built (!machine') (building) (more));
()
end))
end));
let i = ((i) + (1)) in
(loop_1 (i))
end)
else (let answer = (match building with
| Some (out) -> (Heap.Reference (out))
| None -> (!answer')) in
(if (((Machine.is_running (!machine'))) && (((((walk) = (Map))) && ((U64.is_lt (i) (count)))))) then (begin
let fault = (Rstr.concat (map_shortened_unsupported) ((Value_rules.line_note ((call : array_call).at)))) in
(Machine.with_fault (!machine') (fault))
end)
else ((if (Machine.is_running (!machine')) then (begin
(Machine.with_result (!machine') ((call : array_call).result_at) (answer))
end)
else (begin
!machine'
end))))))
in
loop_1 i
end

and array_walk_back_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) (call : array_call) (walk : array_walk_back_argument) : Machine.machine =
begin
let callback = (callback_of (machine) (call)) in
let machine' = (machine) in
let k = ((Instructions.item_count (machine) ((call : array_call).id))) in
let answer = ref ((match walk with
| Find_last -> (Heap.Undefined)
| Find_last_index -> (Heap.Number (-1.0)))) in
let going = ref (true) in
let rec loop_1 k machine' =
(if ((!going) && ((U64.is_gt (k) (0)))) then (begin
let k = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 1036) *)
(U64.minus (k) (1)) in
let item = (Instructions.item_at (machine') ((call : array_call).id) (k)) in
let ({ machine = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1039) *)
after; value = value; _ } : answered) = (answered ((let evaluated_3 = (Machine.pushed (machine') (item)) in
let evaluated_5 = (Rlist.of_list [ item; Heap.Number ((U64.to_f64 (k))); Heap.Reference ((call : array_call).id) ]) in
(call_function_effect (host) (program) (evaluated_3) ~callee:(callback) ~arguments:(evaluated_5) ~at:((call : array_call).at))))) in
let machine' = (if (Machine.is_running (after)) then (begin
(Machine.dropped (after) (1))
end)
else (begin
after
end)) in
(if (((Machine.is_running (machine'))) && ((Value_rules.is_truthy (value)))) then (begin
answer := (match walk with
| Find_last -> (item)
| Find_last_index -> (Heap.Number ((U64.to_f64 (k)))));
going := false;
()
end));
going := ((!going) && ((Machine.is_running (machine'))));
(loop_1 (k) (machine'))
end)
else ((if (Machine.is_running (machine')) then (begin
(Machine.with_result (machine') ((call : array_call).result_at) (!answer))
end)
else (begin
machine'
end))))
in
loop_1 k machine'
end

and collection_walk_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) ~id:(id) ~count:(count) ~result_at:(result_at) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1398) *)
at) : Machine.machine =
begin
let callback = (if (U64.is_eq (count) (0)) then (begin
Heap.Undefined
end)
else (begin
(Machine.value_at (machine) (count))
end)) in
let machine' = ref (machine) in
let i = (0) in
let going = ref (true) in
let rec loop_1 i =
(if ((!going) && ((Machine.is_running (!machine')))) then (begin
let ({ step = step; after = place; _ } : Collection_rules.stepped) = (Collection_rules.step_at ((!machine' : Machine.machine).cells) (id) ((Heap.Entries : Heap.view)) (i)) in
let i = place in
(match step with
| Collection_rules.Yield_pair (key, value) -> (begin
let ({ machine = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1412) *)
after; value = _; _ } : answered) = (answered ((call_function_effect (host) (program) (!machine') ~callee:(callback) ~arguments:((Rlist.of_list [ value; key; Heap.Reference (id) ])) ~at:(at)))) in
machine' := after;
()
end)
| Collection_rules.Skip -> (())
| (Collection_rules.Yield (_) | Collection_rules.Ended) -> (begin
going := false;
()
end));
(loop_1 (i))
end)
else ((if (Machine.is_running (!machine')) then (begin
(Machine.with_result (!machine') (result_at) (Heap.Undefined))
end)
else (begin
!machine'
end))))
in
loop_1 i
end

and plain_called_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) (site : Bytecode.call_site) : Machine.machine =
begin
let result_at = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 473) *)
(U64.minus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 473) *)
(U64.minus ((machine : Machine.machine).top) ((site : Bytecode.call_site).count))) (1)) in
let calling = ({ count = (site : Bytecode.call_site).count; result_at = result_at; naming = Instructions.Written ((site : Bytecode.call_site).callee); at = (site : Bytecode.call_site).at; receiving = Instructions.Not_given } : Instructions.calling) in
(called_effect (host) (program) (machine) (calling))
end

and spread_called_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) ~callee:(callee) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 485) *)
at) : Machine.machine =
begin
let ({ machine = unpacked; count = count; _ } : Instructions.received) = (Instructions.spread_unpacked (machine)) in
let calling = ({ count = count; result_at = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 489) *)
(U64.minus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 489) *)
(U64.minus ((unpacked : Machine.machine).top) (count))) (1)); naming = Instructions.Written (callee); at = at; receiving = Instructions.Not_given } : Instructions.calling) in
(called_effect (host) (program) (unpacked) (calling))
end

and spread_method_called_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) ~name:(name) ~callee:(callee) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 498) *)
at) : Machine.machine =
begin
let ({ machine = unpacked; count = count; _ } : Instructions.received) = (Instructions.spread_unpacked (machine)) in
(method_called_effect (host) (program) (unpacked) ~name:(name) ~site:(({ count = count; callee = callee; at = at } : Bytecode.call_site)))
end

let closure_called_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) ~environment:(environment) ~arguments:(arguments) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 768) *)
at) : Machine.machine =
begin
let result_at = (machine : Machine.machine).top in
let machine' = ((Machine.pushed (machine) (Heap.Reference (environment)))) in
let machine' = Rlist.fold_left (fun machine' argument ->
begin
let machine' = (Machine.pushed (machine') (argument)) in
machine'
end) machine' (arguments) in
let floor = (U64.plus ((machine' : Machine.machine).depth) (1)) in
let calling = ({ count = (Rlist.len (arguments)); result_at = result_at; naming = Instructions.Shown; at = at; receiving = Instructions.Not_given } : Instructions.calling) in
(if (U64.is_gte ((machine' : Machine.machine).depth) (max_callback_depth)) then (begin
(Instructions.stack_exceeded (machine') (at))
end)
else (begin
let entered = (Instructions.closure_entered (program) (machine') ~environment:(environment) ~calling:(calling)) in
(if (U64.is_gte ((entered : Machine.machine).depth) (floor)) then (begin
(loop_effect (host) (program) (entered) (floor))
end)
else (begin
entered
end))
end))
end

(* port-suspect 4 long-function: 66 lines (Roc line 681) *)
let event_run_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) (index : int) : Machine.machine =
begin
let event = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 682) *)
(match (Rlist.get (((machine : Machine.machine).events : Events.queue).pending_events) (index)) with Ok value -> value | Error _ -> (Crash.crash "Vm.event_run!: Events.earliest names an event the queue has")) in
let taken = ({ (machine) with events = (Events.with_event_taken ((machine : Machine.machine).events) (index) ((event : Events.event).due)) } : Machine.machine) in
(match (event : Events.event).happening with
| Events.Timed { timer = timer; callback = callback; every = every; _ } -> (begin
let firing = ({ ((budgeted_for (taken) (Machine.Timer_callback))) with events = (Events.with_firing ((taken : Machine.machine).events) (Events.Firing (timer))) } : Machine.machine) in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 690) *)
let after = (answer_dropped ((call_function_effect (host) (program) (firing) ~callee:(callback) ~arguments:(Rlist.empty) ~at:((event : Events.event).site)))) in
let again = ((((after : Machine.machine).events : Events.queue).firing) = (Events.Firing (timer))) in
let idle = ({ (after) with events = (Events.with_firing ((after : Machine.machine).events) (Events.Idle)) } : Machine.machine) in
(match every with
| Events.Every (period) when again -> (({ (idle) with events = (Events.with_event ((idle : Machine.machine).events) (({ due = (F64.plus ((event : Events.event).due) (period)); site = (event : Events.event).site; happening = (Events.Timed { timer = timer; callback = callback; every = every }) } : Events.with_event_argument))) } : Machine.machine))
| _ -> (idle))
end)
| Events.Framed (closure, number) -> (begin
let framing = (budgeted_for (taken) (Machine.Frame_call)) in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 712) *)
let after = (answer_dropped ((closure_called_effect (host) (program) (framing) ~environment:((closure : Heap.closure).scope) ~arguments:((Rlist.of_list [ Heap.Number ((Events.frame_time (number))) ])) ~at:((event : Events.event).site)))) in
let next = (let evaluated_1 = (Events.frame_due ((U64.plus (number) (1)))) in
let evaluated_3 = Events.Framed (closure, (U64.plus (number) (1))) in
({ due = evaluated_1; site = (event : Events.event).site; happening = evaluated_3 } : Events.with_event_argument)) in
({ (after) with events = (Events.with_event ((after : Machine.machine).events) (next)) } : Machine.machine)
end)
| Events.Clicked (x, y) -> ((match ((taken : Machine.machine).events : Events.queue).on_click with
| Events.Handler { handler = handler; site = site; _ } -> (begin
let clicking = (budgeted_for (taken) (Machine.Click_handler)) in
(answer_dropped ((call_function_effect (host) (program) (clicking) ~callee:(handler) ~arguments:((Rlist.of_list [ Heap.Number (x); Heap.Number (y) ])) ~at:(site))))
end)
| Events.No_handler -> (taken)))
| Events.Collected { cells = cells; before = 
(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 730) *)
before; live = live; _ } -> ((match ((taken : Machine.machine).events : Events.queue).on_collect with
| Events.Handler { handler = handler; site = site; _ } -> (begin
let counts = (let evaluated_1 = ({ key = "cells"; value = Heap.Number ((U64.to_f64 (cells))) } : Heap.property) in
let evaluated_2 = ({ key = "live"; value = Heap.Number ((U64.to_f64 (live))) } : Heap.property) in
let evaluated_3 = ({ key = "before"; value = Heap.Number ((U64.to_f64 (before))) } : Heap.property) in
(Rlist.of_list [ evaluated_1; evaluated_2; evaluated_3 ])) in
let ({ machine = made; id = id; _ } : Machine.placed) = (Machine.placed ((budgeted_for (taken) (Machine.Collect_handler))) (Heap.Object (counts))) in
(answer_dropped ((call_function_effect (host) (program) (made) ~callee:(handler) ~arguments:((Rlist.of_list [ Heap.Reference (id) ])) ~at:(site))))
end)
| Events.No_handler -> (taken))))
end

let drained_effect (host : Canvas.host) (program : Bytecode.program) (machine : Machine.machine) : Machine.machine =
begin
let machine' = ref (machine) in
let ran = ref (0) in
let going = ref (true) in
while !going do
begin
(match (Events.earliest (((!machine' : Machine.machine).events : Events.queue).pending_events) ((F64.div_by (1.0) (0.0)))) with
| Some (index) when (Machine.is_running (!machine')) -> (begin
(if (U64.is_gte (!ran) (Events.callback_limit)) then (begin
machine' := (Machine.with_fault (!machine') (("the program ran past its budget of " ^ ((U64.to_str (Events.callback_limit))) ^ " timer callbacks")));
going := false;
()
end)
else (begin
machine' := (event_run_effect (host) (program) (!machine') (index));
ran := ((!ran) + (1));
()
end))
end)
| _ -> (begin
going := false;
()
end))
end
done;
!machine'
end

let standing_of (machine : Machine.machine) : standing =
(match (machine : Machine.machine).status with
| (Run_status.Running | Run_status.Finished) -> (Running)
| Run_status.Faulted (why) -> ((Faulted (why) : standing))
| Run_status.Thrown (boxed) -> (begin
let ({ value = value; site = site; _ } : Run_status.throw) = boxed in
(match (Value_rules.uncaught_ending ((machine : Machine.machine).cells) (value) (site)) with
| Value_rules.Uncaught (line) -> ((Uncaught (line) : standing))
| Value_rules.Faulted (why) -> ((Faulted (why) : standing)))
end))

let first_frame_queued (machine : Machine.machine) (program : Bytecode.program) : Machine.machine =
begin
let held = (match (program : Bytecode.program).frame with
| Some (Bytecode.Slot (slot)) -> (Some ((Machine.slot_value (machine) (slot))))
| Some (Bytecode.Boxed (slot)) -> ((Machine.box_content (machine) ((Machine.box_of (machine) (slot)))))
| None -> (None)) in
let closure = (match held with
| Some (Heap.Reference (id)) -> ((match (Heap.cell_at ((machine : Machine.machine).cells) (id)) with
| Heap.Fun (found) -> (Some (found))
| _ -> (None)))
| _ -> (None)) in
(match closure with
| Some (found) -> (begin
let event = ({ due = (Events.frame_due (0)); site = ((found : Heap.closure).fun_ : Ast.function_definition).position; happening = Events.Framed (found, 0) } : Events.with_event_argument) in
({ (machine) with events = (Events.with_event ((machine : Machine.machine).events) (event)) } : Machine.machine)
end)
| None -> (machine))
end

(* port-suspect 4 long-function: 44 lines (Roc line 142) *)
let start_effect (host : Canvas.host) (program : Bytecode.program) (settings : settings) : session =
begin
let ({ cells = cells; values = builtins; _ } : Builtin_rules.globals_result) = (Builtin_rules.globals (Rlist.empty) ((settings).library)) in
let begun = ({ cells = cells; stack = Rlist.empty; top = 0; frames = Rlist.empty; depth = 0; handlers = Rlist.empty; handler_count = 0; events = Events.at_start; code = (program : Bytecode.program).main; pc = 0; base = 0; builtins = builtins; free = Heap.None_free; collecting = ({ schedule = (match (settings).collecting with
| Doubling -> (Machine.Doubling (Collector.least_threshold))
| Every_allocation -> ((Machine.Every_allocation { length = (Rlist.len (cells)); free = Heap.None_free }))); collections = 0 } : Machine.collecting); status = Run_status.running; steps = 0; effects = 0; budget = ({ step_limit = (settings : settings).steps; effect_limit = (settings : settings).effects; budgeted = Machine.The_program } : Machine.budget); turtle = Canvas.turtle_start } : Machine.machine) in
let main = (Machine.code_of (program) ((program : Bytecode.program).main)) in
let entered = (Instructions.frame_filled (begun) (({ code = main; given = 0; boxes = Rlist.empty } : Instructions.frame_filled_argument))) in
let finished = (loop_effect (host) (program) (entered) (0)) in
let machine = (match (finished : Machine.machine).status with
| Run_status.Finished -> (begin
let going = ({ (finished) with status = Run_status.Running } : Machine.machine) in
(match (settings).library with
| Ast.Canvas -> ((first_frame_queued (going) (program)))
| Ast.Core -> (going))
end)
| _ -> (finished)) in
({ machine = machine; program = program } : session)
end

let run_effect (host : Canvas.host) (program : Bytecode.program) (settings : settings) : outcome =
begin
let ({ machine = begun; program = _; _ } : session) = (start_effect (host) (program) (settings)) in
let ended = (drained_effect (host) (program) (begun)) in
let ending = (match (standing_of (ended)) with
| Running -> (Finished)
| Faulted (why) -> ((Faulted (why) : ending))
| Uncaught (line) -> ((Uncaught (line) : ending))) in
let live = (Collector.reached_count ((Collector.marked ((ended : Machine.machine).cells) ((Machine.roots (ended)))))) in
let collections = ((ended : Machine.machine).collecting : Machine.collecting).collections in
({ ending = ending; steps = (ended : Machine.machine).steps; cells = (Rlist.len ((ended : Machine.machine).cells)); live = live; collections = collections } : outcome)
end

let tick_effect (host : Canvas.host) (session : session) (seconds : float) (limits : limits) : session =
begin
let ({ machine = 
(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 193) *)
before; program = program; _ } : session) = session in
(if (not ((Machine.is_running (before)))) then (begin
({ machine = before; program = program } : session)
end)
else (begin
let until = (F64.times (seconds) (1000.0)) in
let machine = ref (({ (before) with steps = 0; effects = 0; budget = ({ ((before : Machine.machine).budget) with step_limit = (limits : limits).steps; effect_limit = (limits : limits).effects } : Machine.budget) } : Machine.machine)) in
let going = ref (true) in
while !going do
begin
(match (Events.earliest (((!machine : Machine.machine).events : Events.queue).pending_events) (until)) with
| Some (index) when (Machine.is_running (!machine)) -> (begin
machine := (event_run_effect (host) (program) (!machine) (index));
()
end)
| _ -> (begin
going := false;
()
end))
end
done;
let clocked = ({ (!machine) with events = (Events.with_clock_at ((!machine : Machine.machine).events) (until)) } : Machine.machine) in
({ machine = clocked; program = program } : session)
end))
end

let with_click (session : session) (x : float) (y : float) : session =
begin
let ({ machine = machine; program = program; _ } : session) = session in
let queue = (machine : Machine.machine).events in
(match (queue : Events.queue).on_click with
| Events.Handler { handler = _; site = site; _ } when (Machine.is_running (machine)) -> (begin
let clicked = (Events.with_event (queue) (({ due = (queue : Events.queue).clock; site = site; happening = Events.Clicked (x, y) } : Events.with_event_argument))) in
({ machine = ({ (machine) with events = clicked } : Machine.machine); program = program } : session)
end)
| _ -> (({ machine = machine; program = program } : session)))
end

let waits (session : session) : bool =
begin
let queue = ((session : session).machine : Machine.machine).events in
(((Machine.is_running ((session : session).machine))) && ((((not ((Rlist.is_empty ((queue : Events.queue).pending_events))))) || (not (Events.queue_on_click_is_eq ((queue : Events.queue).on_click) (Events.No_handler))))))
end

let standing (session : session) : standing =
(standing_of ((session : session).machine))

let cell_count (session : session) : int =
(Rlist.len (((session : session).machine : Machine.machine).cells))

let in_use_count (session : session) : int =
(Heap.in_use_count (((session : session).machine : Machine.machine).cells) (((session : session).machine : Machine.machine).free))
