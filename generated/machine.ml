(* Generated from js/roc/Machine.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type schedule_every_allocation = 
(* port-suspect 2 anonymous-record-type: named for the record Schedule's EveryAllocation holds (Roc line 74) *)
{ length : int; free : Heap.free }

type budgeted = The_program | Frame_call | Timer_callback | Click_handler | Collect_handler

type budget = { step_limit : int; effect_limit : int; budgeted : budgeted }

type schedule = Doubling of int | Every_allocation of schedule_every_allocation

type collecting = { schedule : schedule; collections : int }

type frame = { code : int; pc : int; base : int; result_at : int }

type handler = { depth : int; code : int; pc : int; base : int; top : int; kind : Bytecode.handling }

type status = Running | Finished | Faulted of Rstr.t | Thrown of Value_rules.throw

type machine = { cells : Heap.cell Rlist.t; stack : Heap.value Rlist.t; top : int; frames : frame Rlist.t; depth : int; handlers : handler Rlist.t; handler_count : int; events : Events.queue; code : int; pc : int; base : int; builtins : Heap.value Rlist.t; free : Heap.free; collecting : collecting; status : status; steps : int; effects : int; budget : budget; turtle : Canvas.turtle }

type placed = { machine : machine; id : int }

type lent = { cells : Heap.cell Rlist.t; machine : machine }

type collected_result = 
(* port-suspect 2 anonymous-record-type: named for the record collected takes as result (Roc line 294) *)
{ machine : machine; live : int }

type box_content_result = 
(* port-suspect 2 anonymous-union-type: named for the union box_content takes as result (Roc line 400) *)
Heap.value option

let budgeted_text (budgeted : budgeted) : Rstr.t =
(match budgeted with
| The_program -> ("the program")
| Frame_call -> ("frame(t)")
| Timer_callback -> ("a timer's callback")
| Click_handler -> ("the click handler")
| Collect_handler -> ("the collect handler"))

let code_of (program : Bytecode.program) (code : int) : Bytecode.code =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 115) *)
(match (Rlist.get ((program : Bytecode.program).codes) (code)) with Ok value -> value | Error _ -> (Crash.crash "Machine.code_of: a closure names code the program has"))

let is_running (machine : machine) : bool =
(match (machine).status with
| Running -> (true)
| _ -> (false))

let with_fault (machine : machine) (why : Rstr.t) : machine =
(match (machine).status with
| Running -> (({ (machine) with status = Faulted (why) } : machine))
| _ -> (machine))

let lent (machine : machine) : lent =
begin
let cells = (machine : machine).cells in
({ cells = cells; machine = ({ (machine) with cells = Rlist.empty } : machine) } : lent)
end

let placed (machine : machine) (cell : Heap.cell) : placed =
begin
let ({ cells = cells; machine = rest; _ } : lent) = (lent (machine)) in
let made = (Heap.allocated (cells) ((rest : machine).free) (cell)) in
({ machine = ({ (rest) with cells = (made : Heap.allocated).cells; free = (made : Heap.allocated).free } : machine); id = (made : Heap.allocated).id } : placed)
end

let with_error (machine : machine) (name : Heap.error_name) (message : Rstr.t) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 131) *)
at : Lexer.source_position) : machine =
begin
let ({ machine = made; id = id; _ } : placed) = (placed (machine) (Heap.Failure (name, message))) in
({ (made) with status = Thrown (({ value = Heap.Reference (id); site = at } : Value_rules.throw)) } : machine)
end

let stepped (machine : machine) : machine =
begin
let budget = (machine).budget in
(if (U64.is_gte ((machine).steps) ((budget).step_limit)) then (begin
(with_fault (machine) ((((budgeted_text ((budget).budgeted))) ^ " ran past its budget of " ^ ((U64.to_str ((budget).step_limit))) ^ " steps")))
end)
else (begin
({ (machine) with steps = (U64.plus ((machine).steps) (1)) } : machine)
end))
end

let pushed (machine : machine) (value : Heap.value) : machine =
(if (U64.is_lt ((machine : machine).top) ((Rlist.len ((machine).stack)))) then (begin
(let evaluated_2 = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 157) *)
(match (Rlist.set ((machine).stack) ((machine : machine).top) (value)) with Ok value -> value | Error _ -> (Crash.crash "Machine.pushed: below the stack's end")) in
let evaluated_3 = (U64.plus ((machine : machine).top) (1)) in
({ (machine) with stack = evaluated_2; top = evaluated_3 } : machine))
end)
else (begin
({ (machine) with stack = (Rlist.append ((machine).stack) (value)); top = (U64.plus ((machine : machine).top) (1)) } : machine)
end))

let value_at (machine : machine) (depth : int) : Heap.value =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 166) *)
(match (Rlist.get ((machine).stack) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 166) *)
(U64.minus ((machine : machine).top) (depth)))) with Ok value -> value | Error _ -> (Crash.crash "Machine.value_at: the compiler pushes what an instruction takes"))

let dropped (machine : machine) (count : int) : machine =
begin
let stack = ((machine).stack) in
let at = (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 172) *)
(U64.minus ((machine : machine).top) (count))) in
let rec loop_1 at stack =
(if (U64.is_lt (at) ((machine : machine).top)) then (begin
let stack = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 174) *)
(match (Rlist.set (stack) (at) (Heap.Null)) with Ok value -> value | Error _ -> (Crash.crash "Machine.dropped: below the stack's end")) in
let at = (U64.plus (at) (1)) in
(loop_1 (at) (stack))
end)
else (({ (machine) with stack = stack; top = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 177) *)
(U64.minus ((machine : machine).top) (count)) } : machine)))
in
loop_1 at stack
end

let with_result (machine : machine) (place : int) (value : Heap.value) : machine =
begin
let cleared = (dropped (machine) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 185) *)
(U64.minus ((machine : machine).top) (place)))) in
(pushed (cleared) (value))
end

let replaced (machine : machine) (count : int) (value : Heap.value) : machine =
(with_result (machine) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 191) *)
(U64.minus ((machine : machine).top) (count))) (value))

let duplicated_pair (machine : machine) : machine =
begin

(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 195) *)
let under = (value_at (machine) (2)) in
let over = (value_at (machine) (1)) in
(pushed ((pushed (machine) (under))) (over))
end

let nipped (machine : machine) : machine =
(replaced (machine) (2) ((value_at (machine) (1))))

let swapped (machine : machine) : machine =
begin

(* port-suspect 1 bare-preposition-name: under is a preposition alone (Roc line 205) *)
let under = (value_at (machine) (2)) in
let over = (value_at (machine) (1)) in
(pushed ((pushed ((dropped (machine) (2))) (over))) (under))
end

let rotated (machine : machine) : machine =
begin
let first = (value_at (machine) (3)) in
let second = (value_at (machine) (2)) in
let third = (value_at (machine) (1)) in
(pushed ((pushed ((pushed ((dropped (machine) (3))) (second))) (third))) (first))
end

let slot_value (machine : machine) (slot : int) : Heap.value =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 222) *)
(match (Rlist.get ((machine).stack) ((U64.plus ((machine : machine).base) (slot)))) with Ok value -> value | Error _ -> (Crash.crash "Machine.slot_value: a slot of the frame"))

let with_slot (machine : machine) (slot : int) (value : Heap.value) : machine =
({ (machine) with stack = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 227) *)
(match (Rlist.set ((machine).stack) ((U64.plus ((machine : machine).base) (slot))) (value)) with Ok value -> value | Error _ -> (Crash.crash "Machine.with_slot: a slot of the frame")) } : machine)

let local_set (machine : machine) (slot : int) : machine =
(dropped ((with_slot (machine) (slot) ((value_at (machine) (1))))) (1))

let arguments_of (machine : machine) (count : int) : Heap.value Rlist.t =
begin
let values = ((Rlist.with_capacity (count))) in
let at = (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 242) *)
(U64.minus ((machine : machine).top) (count))) in
let rec loop_1 at values =
(if (U64.is_lt (at) ((machine : machine).top)) then (begin
let values = (Rlist.append (values) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 244) *)
(match (Rlist.get ((machine).stack) (at)) with Ok value -> value | Error _ -> (Crash.crash "Machine.arguments_of: below the stack's end")))) in
let at = (U64.plus (at) (1)) in
(loop_1 (at) (values))
end)
else (values))
in
loop_1 at values
end

let allocated (machine : machine) (cell : Heap.cell) : machine =
begin
let ({ machine = made; id = id; _ } : placed) = (placed (machine) (cell)) in
(pushed (made) (Heap.Reference (id)))
end

let is_collection_due (machine : machine) : bool =
(match ((machine).collecting).schedule with
| Doubling (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 273) *)
at) -> ((((((machine : machine).free) = (Heap.None_free))) && ((U64.is_gte ((Rlist.len ((machine : machine).cells))) (at)))))
| Every_allocation (left) -> (((not (U64.is_eq ((Rlist.len ((machine : machine).cells))) ((left).length))) || ((((machine : machine).free) <> ((left : schedule_every_allocation).free))))))

let with_collection_heard (machine : machine) (heard : Canvas.collection) : machine =
begin
let queue = (machine).events in
(match (queue : Events.queue).on_collect with
| Events.Handler { handler = _; site = site; _ } -> (begin
let held = (Events.with_event (queue) (({ due = (queue : Events.queue).clock; site = site; happening = Events.Collected (heard) } : Events.with_event_argument))) in
({ (machine) with events = held } : machine)
end)
| Events.No_handler -> (machine))
end

let roots (machine : machine) : int Rlist.t =
begin
let builtins = (machine).builtins in
let ids = ref ((Rlist.with_capacity ((U64.plus ((machine : machine).top) ((Rlist.len (builtins))))))) in
let at = (0) in
let rec loop_1 at =
(if (U64.is_lt (at) ((machine : machine).top)) then (begin
ids := (Collector.with_value_root (!ids) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 322) *)
(match (Rlist.get ((machine).stack) (at)) with Ok value -> value | Error _ -> (Crash.crash "Machine.roots: below the stack's top"))));
let at = ((at) + (1)) in
(loop_1 (at))
end)
else (Rlist.iter (builtins) (fun builtin ->
begin
ids := (Collector.with_value_root (!ids) (builtin));
()
end);
(match (machine).status with
| Thrown (boxed) -> (begin
ids := (Collector.with_value_root (!ids) ((boxed : Value_rules.throw).value));
()
end)
| (Running | Finished | Faulted (_)) -> (()));
let events = (machine).events in
Rlist.iter ((events : Events.queue).pending_events) (fun event ->
begin
ids := (match (event : Events.event).happening with
| Events.Timed { timer = _; callback = callback; every = _; _ } -> ((Collector.with_value_root (!ids) (callback)))
| Events.Framed (closure, _) -> (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 338) *)
(Rlist.append (!ids) ((closure : Heap.closure).scope)))
| (Events.Clicked (_, _) | Events.Collected (_)) -> (!ids));
()
end);
(match (events : Events.queue).on_click with
| Events.Handler { handler = handler; site = _; _ } -> (begin
ids := (Collector.with_value_root (!ids) (handler));
()
end)
| Events.No_handler -> (()));
(match (events : Events.queue).on_collect with
| Events.Handler { handler = handler; site = _; _ } -> (begin
ids := (Collector.with_value_root (!ids) (handler));
()
end)
| Events.No_handler -> (()));
!ids))
in
loop_1 at
end

let collected (machine : machine) : collected_result =
begin
let marks = (Collector.marked ((machine : machine).cells) ((roots (machine)))) in
let ({ cells = cells; machine = rest; _ } : lent) = (lent (machine)) in
let ({ cells = swept; free = free; live = live; _ } : Collector.swept) = (Collector.swept (cells) (marks)) in

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 299) *)
let before = (rest).collecting in
let schedule = (match (before).schedule with
| Doubling (_) -> (Doubling ((U64.max (Collector.least_threshold) ((U64.times (2) (live))))))
| Every_allocation (_) -> ((Every_allocation { length = (Rlist.len (swept)); free = free }))) in
let collecting = ({ schedule = schedule; collections = (U64.plus ((before).collections) (1)) } : collecting) in
({ machine = ({ (rest) with cells = swept; free = free; collecting = collecting } : machine); live = live } : collected_result)
end

let shell (cells : Heap.cell Rlist.t) (rest : machine) : Value_rules.machine =
({ cells = cells; free = (rest : machine).free; status = Value_rules.Running } : Value_rules.machine)

let with_rules (machine : machine) (rules : Value_rules.machine) : machine =
({ (machine) with cells = (rules : Value_rules.machine).cells; free = (rules : Value_rules.machine).free } : machine)

let with_got (machine : machine) (got : Value_rules.got) (place : int) : machine =
begin
let ({ machine = ruled; value = value; _ } : Value_rules.got) = got in
(match (ruled : Value_rules.machine).status with
| Value_rules.Running -> ((with_result ((with_rules (machine) (ruled))) (place) (value)))
| Value_rules.Faulted (why) -> (({ ((with_rules (machine) (ruled))) with status = Faulted (why) } : machine))
| Value_rules.Thrown (boxed) -> (({ ((with_rules (machine) (ruled))) with status = Thrown (boxed) } : machine)))
end

let box_of (machine : machine) (slot : int) : int =
(match (slot_value (machine) (slot)) with
| Heap.Reference (id) -> (id)
| _ -> ((Crash.crash "Machine.box_of: the compiler names a boxed variable's slot, which holds its box")))

let box_content (machine : machine) (box : int) : box_content_result =
(match (Heap.cell_at ((machine : machine).cells) (box)) with
| Heap.Variable (value) -> (Some (value))
| Heap.Unready_variable -> (None)
| _ -> ((Crash.crash "Machine.box_content: a boxed slot holds a box")))

let with_box (machine : machine) (box : int) (value : Heap.value) : machine =
({ (machine) with cells = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 410) *)
(match (Rlist.set ((machine : machine).cells) (box) (Heap.Variable (value))) with Ok value -> value | Error _ -> (Crash.crash "Machine.with_box: a box the heap has")) } : machine)
