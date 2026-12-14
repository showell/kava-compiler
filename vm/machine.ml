(* Cut over from the transpiler's output for js/roc/Machine.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type budgeted = The_program | Frame_call | Timer_callback | Click_handler | Collect_handler

type budget = { step_limit : int; effect_limit : int; budgeted : budgeted }

type schedule = Doubling | Every_allocation

(* When the next collection is due: the doubling schedule's threshold, or
   collecting at every allocation since the mark. *)
type due = Doubling_at of int | Every_allocation_since of Heap_store.allocation_mark

type collecting = { due : due; collections : int }

type frame = { code : int; pc : int; base : int; result_at : int }

type handler = { depth : int; code : int; pc : int; base : int; top : int; kind : Bytecode.handling }

type machine = { store : Heap_store.t; stack : Heap.value Rlist.t; top : int; frames : frame Rlist.t; depth : int; handlers : handler Rlist.t; handler_count : int; events : Events.queue; code : int; pc : int; base : int; builtins : Heap.value Rlist.t; collecting : collecting; status : Run_status.t; steps : int; effects : int; budget : budget; turtle : Canvas.turtle; generation : int }

type placed = { machine : machine; id : int }


type collected = { machine : machine; heard : Canvas.sweep }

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

let is_running (machine : machine) : bool = Run_status.is_running machine.status

let with_fault (machine : machine) (why : Rstr.t) : machine =
  { machine with status = Run_status.faulted machine.status why }

let store (machine : machine) : Heap_store.t = machine.store

let with_store (machine : machine) (store : Heap_store.t) : machine = { machine with store }

let placed (machine : machine) (cell : Heap.cell) : placed =
  let made = Heap_store.placed (store machine) cell in
  { machine = with_store machine made.store; id = made.id }

(* An error made and thrown, by the value rules' one rule for it. Only a
   running machine throws one. *)
let with_error (machine : machine) (name : Heap.error_name) (message : Rstr.t) (site : Lexer.source_position) : machine =
  if not (Run_status.is_running machine.status) then
    Crash.crash "Machine.with_error: only a running machine makes and throws an error";
  let ruled = Value_rules.with_error { store = machine.store; status = machine.status } name message site in
  { machine with store = ruled.store; status = ruled.status }

(* The one text of a budget run past: "<who> ran past its budget of <n> <what>". *)
let past_budget_text (who : Rstr.t) (limit : int) (what : Rstr.t) : Rstr.t =
  who ^ " ran past its budget of " ^ U64.to_str limit ^ " " ^ what

let stepped (machine : machine) : machine =
begin
let budget = (machine).budget in
(if (U64.is_gte ((machine).steps) ((budget).step_limit)) then (begin
(with_fault (machine) ((past_budget_text (budgeted_text budget.budgeted) budget.step_limit "steps")))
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

(* The top count values as a list, for a cell that keeps them. *)
let top_values (machine : machine) (count : int) : Heap.value Rlist.t =
begin
let values = ((Rlist.with_capacity (count))) in
let at = (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 242) *)
(U64.minus ((machine : machine).top) (count))) in
let rec loop_1 at values =
(if (U64.is_lt (at) ((machine : machine).top)) then (begin
let values = (Rlist.append (values) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 244) *)
(match (Rlist.get ((machine).stack) (at)) with Ok value -> value | Error _ -> (Crash.crash "Machine.top_values: below the stack's end")))) in
let at = (U64.plus (at) (1)) in
(loop_1 (at) (values))
end)
else (values))
in
loop_1 at values
end

(* The top count values, a builtin's arguments. *)
let builtin_arguments (machine : machine) (count : int) : Builtin_arguments.t =
  Builtin_arguments.of_values (top_values machine count)

let allocated (machine : machine) (cell : Heap.cell) : machine =
begin
let ({ machine = made; id = id; _ } : placed) = (placed (machine) (cell)) in
(pushed (made) (Heap.Reference (id)))
end

let is_collection_due (machine : machine) : bool =
(match ((machine).collecting).due with
| Doubling_at (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 273) *)
at) -> ((Heap_store.is_free_list_empty machine.store && U64.is_gte (Heap_store.cells_issued machine.store) at))
| Every_allocation_since (mark) -> (Heap_store.is_allocated_since machine.store mark))

let with_collection_heard (machine : machine) (heard : Canvas.sweep) : machine =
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
| Run_status.Thrown (boxed) -> (begin
ids := (Collector.with_value_root (!ids) ((boxed : Run_status.throw).value));
()
end)
| (Run_status.Running | Run_status.Finished | Run_status.Faulted (_)) -> (()));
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

(* A collection: the cells in use before it (taken first), the sweep, and
   the next collection's schedule. heard is what the collect event says. *)
let collected (machine : machine) : collected =
begin
let in_use_before = Heap_store.cells_in_use machine.store in
let marks = (Collector.marked ((store machine)) ((roots (machine)))) in
let ({ store = swept; live = live; _ } : Heap_store.swept) = (Heap_store.swept machine.store ~is_reached:(Collector.is_reached marks)) in
let due = (match machine.collecting.due with
| Doubling_at (_) -> (Doubling_at ((U64.max (Collector.least_threshold) ((U64.times (2) (live))))))
| Every_allocation_since (_) -> ((Every_allocation_since (Heap_store.allocation_mark swept)))) in
let collecting = ({ due; collections = (U64.plus (machine.collecting.collections) (1)) } : collecting) in
let heard = ({ cells = Heap_store.cells_issued swept; before = in_use_before; live } : Canvas.sweep) in
({ machine = ({ (machine) with store = swept; collecting = collecting } : machine); heard } : collected)
end

(* The cells a collection now would keep. *)
let live_count (machine : machine) : int =
  Collector.reached_count (Collector.marked machine.store (roots machine))

(* The rules' door. The value rules see the machine's heap and a running
   status; with_rules takes their heap back, and with_rule_answer their
   heap and their answer: the value at place while running, else their
   fault or throw. *)
let rules_view (machine : machine) : Value_rules.machine = { store = machine.store; status = Run_status.running }

let with_rules (machine : machine) (rules : Value_rules.machine) : machine =
(with_store machine (rules : Value_rules.machine).store)

let with_rule_answer (machine : machine) (got : Value_rules.got) (place : int) : machine =
begin
let ({ machine = ruled; value = value; _ } : Value_rules.got) = got in
(match (ruled : Value_rules.machine).status with
| Run_status.Running -> ((with_result ((with_rules (machine) (ruled))) (place) (value)))
| stopped -> (({ ((with_rules (machine) (ruled))) with status = stopped } : machine)))
end

let box_of (machine : machine) (slot : int) : int =
(match (slot_value (machine) (slot)) with
| Heap.Reference (id) -> (id)
| _ -> ((Crash.crash "Machine.box_of: the compiler names a boxed variable's slot, which holds its box")))

let box_content (machine : machine) (box : int) : box_content_result =
(match (Heap_store.cell ((store machine)) (box)) with
| Heap.Variable (value) -> (Some (value))
| Heap.Unready_variable -> (None)
| _ -> ((Crash.crash "Machine.box_content: a boxed slot holds a box")))

let with_box (machine : machine) (box : int) (value : Heap.value) : machine =
  with_store machine (Heap_store.with_variable machine.store box value)

(* The value stack, more *)

let pushed_values (machine : machine) (values : Heap.value Rlist.t) : machine =
  Rlist.fold_left (fun pushing value -> pushed pushing value) machine values

let pushed_undefined (machine : machine) (count : int) : machine =
  let rec loop (pushing : machine) (left : int) : machine =
    if left <= 0 then pushing else loop (pushed pushing Heap.Undefined) (left - 1)
  in
  loop machine count

(* The value at depth (1 = the top) replaced. *)
let with_value_at (machine : machine) (depth : int) (value : Heap.value) : machine =
  match Rlist.set machine.stack (U64.minus machine.top depth) value with
  | Ok stack -> { machine with stack }
  | Error _ -> Crash.crash "Machine.with_value_at: below the stack's top"

(* Frames *)

(* The caller's code, pc and base kept as a frame, its answer to go to
   result_at; the callee's code entered at pc 0 with its frame at base. *)
let frame_entered (machine : machine) ~(code : int) ~(base : int) ~(result_at : int) : machine =
  let caller = { code = machine.code; pc = machine.pc; base = machine.base; result_at } in
  let frames =
    if machine.depth < Rlist.len machine.frames then
      match Rlist.set machine.frames machine.depth caller with
      | Ok frames -> frames
      | Error _ -> Crash.crash "Machine.frame_entered: below the frames' end"
    else Rlist.append machine.frames caller
  in
  { machine with frames; depth = machine.depth + 1; code; pc = 0; base }

(* At depth 0 the run is finished; else the top value goes to the caller's
   result_at and the caller goes on. *)
let frame_returned (machine : machine) : machine =
  if machine.depth = 0 then { machine with status = Run_status.finished machine.status }
  else begin
    let value = value_at machine 1 in
    let caller =
      match Rlist.get machine.frames (U64.minus machine.depth 1) with
      | Ok frame -> frame
      | Error _ -> Crash.crash "Machine.frame_returned: a caller waits"
    in
    let back = with_result machine caller.result_at value in
    { back with depth = U64.minus back.depth 1; code = caller.code; pc = caller.pc; base = caller.base }
  end

(* Handlers *)

(* A try's handler at handler_pc, kept with the machine's depth, code,
   base and top. *)
let handler_entered (machine : machine) ~(handler_pc : int) (kind : Bytecode.handling) : machine =
  let waiting = { depth = machine.depth; code = machine.code; pc = handler_pc; base = machine.base; top = machine.top; kind } in
  let handlers =
    if machine.handler_count < Rlist.len machine.handlers then
      match Rlist.set machine.handlers machine.handler_count waiting with
      | Ok handlers -> handlers
      | Error _ -> Crash.crash "Machine.handler_entered: below the handlers' end"
    else Rlist.append machine.handlers waiting
  in
  { machine with handlers; handler_count = machine.handler_count + 1 }

(* A throw in flight caught by the innermost handler at depth floor or
   deeper: its frame back, the stack cut to its top, and the thrown value
   pushed (a finally's handler gets the throw's line and column under it).
   With no such handler the throw goes on. *)
let caught (machine : machine) ~(floor : int) : machine =
  match machine.status with
  | Run_status.Thrown { value; place } when machine.handler_count > 0 ->
    let handler =
      match Rlist.get machine.handlers (machine.handler_count - 1) with
      | Ok waiting -> waiting
      | Error _ -> Crash.crash "Machine.caught: a handler waits"
    in
    if handler.depth < floor then machine
    else begin
      let back =
        { machine with status = Run_status.caught machine.status; handler_count = machine.handler_count - 1;
          depth = handler.depth; code = handler.code; pc = handler.pc; base = handler.base }
      in
      let cleared = dropped back (U64.minus back.top handler.top) in
      match handler.kind with
      | Bytecode.Catching -> pushed cleared value
      | Bytecode.Finishing ->
        let line = pushed cleared (Heap.Number (U64.to_f64 place.line)) in
        pushed (pushed line (Heap.Number (U64.to_f64 place.column))) value
    end
  | Run_status.Thrown _ -> machine
  | Run_status.Running | Run_status.Finished | Run_status.Faulted _ ->
    Crash.crash "Machine.caught: a handler catches only a throw in flight"

(* Starting *)

let started ~(store : Heap_store.t) ~(builtins : Heap.value Rlist.t) ~(main : int) ~(schedule : schedule)
    ~(step_limit : int) ~(effect_limit : int) : machine =
  let due = match schedule with
    | Doubling -> Doubling_at Collector.least_threshold
    | Every_allocation -> Every_allocation_since (Heap_store.allocation_mark store)
  in
  { store; stack = Rlist.empty; top = 0; frames = Rlist.empty; depth = 0; handlers = Rlist.empty; handler_count = 0;
    events = Events.at_start; code = main; pc = 0; base = 0; builtins; collecting = { due; collections = 0 };
    status = Run_status.running; steps = 0; effects = 0; budget = { step_limit; effect_limit; budgeted = The_program };
    turtle = Canvas.turtle_start; generation = 0 }

(* Registers *)

let code (machine : machine) : int = machine.code
let pc (machine : machine) : int = machine.pc
let depth (machine : machine) : int = machine.depth
let top (machine : machine) : int = machine.top
let with_pc (machine : machine) (pc : int) : machine = { machine with pc }
let advanced (machine : machine) : machine = { machine with pc = U64.plus machine.pc 1 }

let builtin_at (machine : machine) (index : int) : Heap.value =
  match Rlist.get machine.builtins index with
  | Ok value -> value
  | Error _ -> Crash.crash "Machine.builtin_at: Resolve places a builtin the library has"

(* A try left without a throw: its handler goes. *)
let handler_left (machine : machine) : machine = { machine with handler_count = U64.minus machine.handler_count 1 }

(* Status *)

let status (machine : machine) : Run_status.t = machine.status
let with_thrown (machine : machine) (throw : Run_status.throw) : machine = { machine with status = Run_status.thrown machine.status throw }
let finished (machine : machine) : machine = { machine with status = Run_status.finished machine.status }
let resumed_for_events (machine : machine) : machine = { machine with status = Run_status.resumed_for_events machine.status }

(* Budgets *)

let steps (machine : machine) : int = machine.steps
let collections (machine : machine) : int = machine.collecting.collections
let budgeted_for (machine : machine) (budgeted : budgeted) : machine = { machine with budget = { machine.budget with budgeted } }

let is_effect_budget_spent (machine : machine) : bool = U64.is_gte machine.effects machine.budget.effect_limit

let with_effects_fault (machine : machine) : machine =
  with_fault machine (past_budget_text (budgeted_text machine.budget.budgeted) machine.budget.effect_limit "effects")

let effect_counted (machine : machine) : machine = { machine with effects = U64.plus machine.effects 1 }

(* A tick's fresh budget: no steps or effects counted, and these limits. *)
let with_limits (machine : machine) ~(steps : int) ~(effects : int) : machine =
  { machine with steps = 0; effects = 0; budget = { machine.budget with step_limit = steps; effect_limit = effects } }

let with_callbacks_fault (machine : machine) ~(limit : int) : machine =
  with_fault machine (past_budget_text "the program" limit "timer callbacks")

(* Events and the turtle *)

let events (machine : machine) : Events.queue = machine.events
let with_events (machine : machine) (events : Events.queue) : machine = { machine with events }
let turtle (machine : machine) : Canvas.turtle = machine.turtle
let with_turtle (machine : machine) (turtle : Canvas.turtle) : machine = { machine with turtle }

(* The linearity guard (until the machine is mutable, P3, which removes
   it). Each machine an operation gives carries a new generation from
   Linearity's one counter; an operation given a machine whose generation
   is not the newest machine's crashes, naming itself: a machine some
   operation already consumed was read or written again. Every exported
   operation below goes through it; the ones above are the unguarded
   bodies. *)

let newest = ref 0

let current (name : string) (machine : machine) : machine =
  if machine.generation <> !newest then
    Crash.crash
      (Printf.sprintf "Machine.%s: a consumed machine was used (its generation %d, the newest %d)" name
         machine.generation !newest);
  machine

let stamped (machine : machine) : machine =
  let generation = Linearity.next_generation () in
  newest := generation;
  { machine with generation }

let started ~store ~builtins ~main ~schedule ~step_limit ~effect_limit : machine =
  stamped (started ~store ~builtins ~main ~schedule ~step_limit ~effect_limit)

let code m = code (current "code" m)
let pc m = pc (current "pc" m)
let depth m = depth (current "depth" m)
let top m = top (current "top" m)
let with_pc m given = stamped (with_pc (current "with_pc" m) given)
let advanced m = stamped (advanced (current "advanced" m))
let builtin_at m index = builtin_at (current "builtin_at" m) index

let pushed m value = stamped (pushed (current "pushed" m) value)
let pushed_values m values = stamped (pushed_values (current "pushed_values" m) values)
let pushed_undefined m count = stamped (pushed_undefined (current "pushed_undefined" m) count)
let value_at m depth = value_at (current "value_at" m) depth
let with_value_at m depth value = stamped (with_value_at (current "with_value_at" m) depth value)
let dropped m count = stamped (dropped (current "dropped" m) count)
let with_result m place value = stamped (with_result (current "with_result" m) place value)
let replaced m count value = stamped (replaced (current "replaced" m) count value)
let duplicated_pair m = stamped (duplicated_pair (current "duplicated_pair" m))
let nipped m = stamped (nipped (current "nipped" m))
let swapped m = stamped (swapped (current "swapped" m))
let rotated m = stamped (rotated (current "rotated" m))
let slot_value m slot = slot_value (current "slot_value" m) slot
let with_slot m slot value = stamped (with_slot (current "with_slot" m) slot value)
let local_set m slot = stamped (local_set (current "local_set" m) slot)
let top_values m count = top_values (current "top_values" m) count
let builtin_arguments m count = builtin_arguments (current "builtin_arguments" m) count

let frame_entered m ~code ~base ~result_at = stamped (frame_entered (current "frame_entered" m) ~code ~base ~result_at)
let frame_returned m = stamped (frame_returned (current "frame_returned" m))
let handler_entered m ~handler_pc kind = stamped (handler_entered (current "handler_entered" m) ~handler_pc kind)
let handler_left m = stamped (handler_left (current "handler_left" m))
let caught m ~floor = stamped (caught (current "caught" m) ~floor)

let status m = status (current "status" m)
let is_running m = is_running (current "is_running" m)
let with_fault m why = stamped (with_fault (current "with_fault" m) why)
let with_thrown m throw = stamped (with_thrown (current "with_thrown" m) throw)
let with_error m name message site = stamped (with_error (current "with_error" m) name message site)
let finished m = stamped (finished (current "finished" m))
let resumed_for_events m = stamped (resumed_for_events (current "resumed_for_events" m))

let stepped m = stamped (stepped (current "stepped" m))
let steps m = steps (current "steps" m)
let budgeted_for m budgeted = stamped (budgeted_for (current "budgeted_for" m) budgeted)
let is_effect_budget_spent m = is_effect_budget_spent (current "is_effect_budget_spent" m)
let with_effects_fault m = stamped (with_effects_fault (current "with_effects_fault" m))
let effect_counted m = stamped (effect_counted (current "effect_counted" m))
let with_limits m ~steps ~effects = stamped (with_limits (current "with_limits" m) ~steps ~effects)
let with_callbacks_fault m ~limit = stamped (with_callbacks_fault (current "with_callbacks_fault" m) ~limit)

let store m = store (current "store" m)
let with_store m given = stamped (with_store (current "with_store" m) given)

let placed m cell : placed =
  let given = placed (current "placed" m) cell in
  { given with machine = stamped given.machine }

let allocated m cell = stamped (allocated (current "allocated" m) cell)
let box_of m slot = box_of (current "box_of" m) slot
let box_content m box = box_content (current "box_content" m) box
let with_box m box value = stamped (with_box (current "with_box" m) box value)

let rules_view m = rules_view (current "rules_view" m)
let with_rules m rules = stamped (with_rules (current "with_rules" m) rules)
let with_rule_answer m got place = stamped (with_rule_answer (current "with_rule_answer" m) got place)

let is_collection_due m = is_collection_due (current "is_collection_due" m)

let collected m : collected =
  let given = collected (current "collected" m) in
  { given with machine = stamped given.machine }

let with_collection_heard m heard = stamped (with_collection_heard (current "with_collection_heard" m) heard)
let live_count m = live_count (current "live_count" m)
let collections m = collections (current "collections" m)

let events m = events (current "events" m)
let with_events m given = stamped (with_events (current "with_events" m) given)
let turtle m = turtle (current "turtle" m)
let with_turtle m given = stamped (with_turtle (current "with_turtle" m) given)
