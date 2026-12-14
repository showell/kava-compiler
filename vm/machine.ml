(* Cut over from the transpiler's output for js/roc/Machine.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

(* One mutable record for the session (P3): every operation that gives a
   machine writes the one it was given and gives it back, so the record is
   never copied. Callers still thread the machine linearly (machine.mli);
   a value read before an operation is not changed by it, but a read
   through the machine after it sees its writes. *)

open Roc

type budgeted = The_program | Frame_call | Timer_callback | Click_handler | Collect_handler

type budget = { step_limit : int; effect_limit : int; budgeted : budgeted }

type schedule = Doubling | Every_allocation

(* When the next collection is due: the doubling schedule's threshold, or
   collecting at every allocation since the mark. *)
type due = Doubling_at of int | Every_allocation_since of Heap_store.allocation_mark

type collecting = { due : due; collections : int }

type handler = { depth : int; code : int; pc : int; base : int; top : int; kind : Bytecode.handling }

(* Every field an operation writes is mutable; builtins never change. The
   cold ones (events, collecting, budget, turtle, status) hold persistent
   values, replaced whole. The value stack is stack's [0, top), written in
   place; the array grows by doubling, so it is replaced, and nothing
   outside this file ever sees it (no operation gives it out). The frames
   are four parallel int arrays, [0, depth) in use (a caller's code, pc,
   base and the place its answer goes), so a call allocates nothing; the
   handlers are handlers' [0, handler_count). Both grow as the stack does
   and stay in this file. *)
type machine = {
  mutable store : Heap_store.t;
  mutable stack : Heap.value array;
  mutable top : int;
  mutable frame_codes : int array;
  mutable frame_pcs : int array;
  mutable frame_bases : int array;
  mutable frame_results : int array;
  mutable depth : int;
  mutable handlers : handler array;
  mutable handler_count : int;
  mutable events : Events.queue;
  mutable code : int;
  mutable pc : int;
  mutable base : int;
  builtins : Heap.value Rlist.t;
  mutable collecting : collecting;
  mutable status : Run_status.t;
  mutable steps : int;
  mutable effects : int;
  mutable budget : budget;
  mutable turtle : Canvas.turtle;
}

type placed = { machine : machine; id : int }

type collected = { machine : machine; heard : Canvas.sweep }

let budgeted_text (budgeted : budgeted) : Rstr.t =
  match budgeted with
  | The_program -> "the program"
  | Frame_call -> "frame(t)"
  | Timer_callback -> "a timer's callback"
  | Click_handler -> "the click handler"
  | Collect_handler -> "the collect handler"

let code_of (program : Bytecode.program) (code : int) : Bytecode.code =
  if code >= 0 && code < Array.length program.codes then Array.unsafe_get program.codes code
  else Crash.crash "Machine.code_of: a closure names code the program has"

let is_running (machine : machine) : bool = Run_status.is_running machine.status

let with_fault (machine : machine) (why : Rstr.t) : machine =
  machine.status <- Run_status.faulted machine.status why;
  machine

let store (machine : machine) : Heap_store.t = machine.store

let with_store (machine : machine) (store : Heap_store.t) : machine =
  machine.store <- store;
  machine

let placed (machine : machine) (cell : Heap.cell) : placed =
  let made = Heap_store.placed machine.store cell in
  machine.store <- made.store;
  { machine; id = made.id }

(* An error made and thrown, by the value rules' one rule for it. Only a
   running machine throws one. *)
let with_error (machine : machine) (name : Heap.error_name) (message : Rstr.t) (site : Lexer.source_position) : machine =
  if not (Run_status.is_running machine.status) then
    Crash.crash "Machine.with_error: only a running machine makes and throws an error";
  let ruled = Value_rules.with_error { store = machine.store; status = machine.status } name message site in
  machine.store <- ruled.store;
  machine.status <- ruled.status;
  machine

(* The one text of a budget run past: "<who> ran past its budget of <n> <what>". *)
let past_budget_text (who : Rstr.t) (limit : int) (what : Rstr.t) : Rstr.t =
  who ^ " ran past its budget of " ^ U64.to_str limit ^ " " ^ what

let stepped (machine : machine) : machine =
  let budget = machine.budget in
  if U64.is_gte machine.steps budget.step_limit then
    with_fault machine (past_budget_text (budgeted_text budget.budgeted) budget.step_limit "steps")
  else begin
    machine.steps <- U64.plus machine.steps 1;
    machine
  end

(* The value stack: the array's one home. Every read and write of a slot
   goes through stack_value and stack_written, which crash outside
   [0, top), and only pushed grows it. *)

let stack_start_capacity : int = 256

let stack_value (machine : machine) (index : int) (crash_text : Rstr.t) : Heap.value =
  if index >= 0 && index < machine.top then Array.unsafe_get machine.stack index else Crash.crash crash_text

let stack_written (machine : machine) (index : int) (value : Heap.value) (crash_text : Rstr.t) : unit =
  if index >= 0 && index < machine.top then Array.unsafe_set machine.stack index value else Crash.crash crash_text

let pushed (machine : machine) (value : Heap.value) : machine =
  let top = machine.top in
  if top = Array.length machine.stack then begin
    let grown = Array.make (2 * top) Heap.Undefined in
    Array.blit machine.stack 0 grown 0 top;
    machine.stack <- grown
  end;
  Array.unsafe_set machine.stack top value;
  machine.top <- top + 1;
  machine

let value_at (machine : machine) (depth : int) : Heap.value =
  stack_value machine (machine.top - depth) "Machine.value_at: the compiler pushes what an instruction takes"

(* The top count values dropped. Their slots are cleared to Null, so the
   array keeps nothing alive above top. *)
let dropped (machine : machine) (count : int) : machine =
  let first = U64.minus machine.top count in
  Array.fill machine.stack first count Heap.Null;
  machine.top <- first;
  machine

let with_result (machine : machine) (place : int) (value : Heap.value) : machine =
  pushed (dropped machine (U64.minus machine.top place)) value

let replaced (machine : machine) (count : int) (value : Heap.value) : machine =
  let place = U64.minus machine.top count in
  with_result machine place value

let duplicated_pair (machine : machine) : machine =
  let lower = value_at machine 2 in
  let upper = value_at machine 1 in
  pushed (pushed machine lower) upper

let nipped (machine : machine) : machine =
  let upper = value_at machine 1 in
  replaced machine 2 upper

let swapped (machine : machine) : machine =
  let lower = value_at machine 2 in
  let upper = value_at machine 1 in
  pushed (pushed (dropped machine 2) upper) lower

let rotated (machine : machine) : machine =
  let first = value_at machine 3 in
  let second = value_at machine 2 in
  let third = value_at machine 1 in
  pushed (pushed (pushed (dropped machine 3) second) third) first

let slot_value (machine : machine) (slot : int) : Heap.value =
  stack_value machine (machine.base + slot) "Machine.slot_value: a slot of the frame"

let with_slot (machine : machine) (slot : int) (value : Heap.value) : machine =
  stack_written machine (machine.base + slot) value "Machine.with_slot: a slot of the frame";
  machine

let local_set (machine : machine) (slot : int) : machine =
  let upper = value_at machine 1 in
  dropped (with_slot machine slot upper) 1

(* The top count values as a list, for a cell that keeps them. *)
let top_values (machine : machine) (count : int) : Heap.value Rlist.t =
  let rec collected (at : int) (values : Heap.value Rlist.t) : Heap.value Rlist.t =
    if U64.is_lt at machine.top then
      collected (at + 1) (Rlist.append values (stack_value machine at "Machine.top_values: below the stack's top"))
    else values
  in
  collected (U64.minus machine.top count) (Rlist.with_capacity count)

(* The top count values, a builtin's arguments. *)
let builtin_arguments (machine : machine) (count : int) : Builtin_arguments.t =
  Builtin_arguments.of_values (top_values machine count)

let allocated (machine : machine) (cell : Heap.cell) : machine =
  let made = placed machine cell in
  pushed made.machine (Heap.Reference made.id)

let is_collection_due (machine : machine) : bool =
  match machine.collecting.due with
  | Doubling_at threshold ->
    Heap_store.is_free_list_empty machine.store && U64.is_gte (Heap_store.cells_issued machine.store) threshold
  | Every_allocation_since mark -> Heap_store.is_allocated_since machine.store mark

let with_collection_heard (machine : machine) (heard : Canvas.sweep) : machine =
  let queue = machine.events in
  (match queue.on_collect with
   | Events.Handler { handler = _; site; _ } ->
     machine.events <-
       Events.with_event queue ({ due = queue.clock; site; happening = Events.Collected heard } : Events.with_event_argument)
   | Events.No_handler -> ());
  machine

let roots (machine : machine) : int Rlist.t =
  let builtins = machine.builtins in
  let ids = ref (Rlist.with_capacity (U64.plus machine.top (Rlist.len builtins))) in
  let rec from_stack (at : int) : unit =
    if U64.is_lt at machine.top then begin
      ids := Collector.with_value_root !ids (stack_value machine at "Machine.roots: below the stack's top");
      from_stack (at + 1)
    end
  in
  from_stack 0;
  Rlist.iter builtins (fun builtin -> ids := Collector.with_value_root !ids builtin);
  (match machine.status with
   | Run_status.Thrown boxed -> ids := Collector.with_value_root !ids boxed.value
   | Run_status.Running | Run_status.Finished | Run_status.Faulted _ -> ());
  let events = machine.events in
  Rlist.iter events.pending_events (fun (event : Events.event) ->
    ids :=
      match event.happening with
      | Events.Timed { timer = _; callback; every = _; _ } -> Collector.with_value_root !ids callback
      | Events.Framed (closure, _) ->
        (* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 338) *)
        Rlist.append !ids closure.scope
      | Events.Clicked (_, _) | Events.Collected _ -> !ids);
  (match events.on_click with
   | Events.Handler { handler; site = _; _ } -> ids := Collector.with_value_root !ids handler
   | Events.No_handler -> ());
  (match events.on_collect with
   | Events.Handler { handler; site = _; _ } -> ids := Collector.with_value_root !ids handler
   | Events.No_handler -> ());
  !ids

(* A collection: the cells in use before it (taken first), the sweep, and
   the next collection's schedule. heard is what the collect event says.
   Every read of the old store and schedule comes before the writes. *)
let collected (machine : machine) : collected =
  let in_use_before = Heap_store.cells_in_use machine.store in
  let marks = Collector.marked machine.store (roots machine) in
  let ({ store = swept; live; _ } : Heap_store.swept) =
    Heap_store.swept machine.store ~is_reached:(Collector.is_reached marks)
  in
  let due =
    match machine.collecting.due with
    | Doubling_at _ -> Doubling_at (U64.max Collector.least_threshold (U64.times 2 live))
    | Every_allocation_since _ -> Every_allocation_since (Heap_store.allocation_mark swept)
  in
  let collecting = ({ due; collections = U64.plus machine.collecting.collections 1 } : collecting) in
  let heard = ({ cells = Heap_store.cells_issued swept; before = in_use_before; live } : Canvas.sweep) in
  machine.store <- swept;
  machine.collecting <- collecting;
  { machine; heard }

(* The cells a collection now would keep. *)
let live_count (machine : machine) : int =
  Collector.reached_count (Collector.marked machine.store (roots machine))

(* The rules' door. The value rules see the machine's heap and a running
   status; with_rules takes their heap back, and with_rule_answer their
   heap and their answer: the value at place while running, else their
   fault or throw. *)
let rules_view (machine : machine) : Value_rules.machine = { store = machine.store; status = Run_status.running }

let with_rules (machine : machine) (rules : Value_rules.machine) : machine = with_store machine rules.store

let with_rule_answer (machine : machine) (got : Value_rules.got) (place : int) : machine =
  let ({ machine = ruled; value; _ } : Value_rules.got) = got in
  let ruled_status = ruled.status in
  let back = with_rules machine ruled in
  match ruled_status with
  | Run_status.Running -> with_result back place value
  | stopped ->
    back.status <- stopped;
    back

let box_of (machine : machine) (slot : int) : int =
  match slot_value machine slot with
  | Heap.Reference id -> id
  | _ -> Crash.crash "Machine.box_of: the compiler names a boxed variable's slot, which holds its box"

let box_content (machine : machine) (box : int) : Heap.value option =
  match Heap_store.cell machine.store box with
  | Heap.Variable value -> Some value
  | Heap.Unready_variable -> None
  | _ -> Crash.crash "Machine.box_content: a boxed slot holds a box"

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
  stack_written machine (machine.top - depth) value "Machine.with_value_at: below the stack's top";
  machine

(* Frames *)

(* The caller's code, pc and base kept as a frame, its answer to go to
   result_at; the callee's code entered at pc 0 with its frame at base. *)
let frames_start_capacity : int = 64

let handlers_start_capacity : int = 16

let int_array_grown (old : int array) (length : int) : int array =
  let grown = Array.make length 0 in
  Array.blit old 0 grown 0 (Array.length old);
  grown

let frame_entered (machine : machine) ~(code : int) ~(base : int) ~(result_at : int) : machine =
  let depth = machine.depth in
  if depth = Array.length machine.frame_codes then begin
    let length = 2 * depth in
    machine.frame_codes <- int_array_grown machine.frame_codes length;
    machine.frame_pcs <- int_array_grown machine.frame_pcs length;
    machine.frame_bases <- int_array_grown machine.frame_bases length;
    machine.frame_results <- int_array_grown machine.frame_results length
  end;
  Array.unsafe_set machine.frame_codes depth machine.code;
  Array.unsafe_set machine.frame_pcs depth machine.pc;
  Array.unsafe_set machine.frame_bases depth machine.base;
  Array.unsafe_set machine.frame_results depth result_at;
  machine.depth <- depth + 1;
  machine.code <- code;
  machine.pc <- 0;
  machine.base <- base;
  machine

(* At depth 0 the run is finished; else the top value goes to the caller's
   result_at and the caller goes on. *)
let frame_returned (machine : machine) : machine =
  if machine.depth = 0 then begin
    machine.status <- Run_status.finished machine.status;
    machine
  end
  else begin
    let value = value_at machine 1 in
    let caller = machine.depth - 1 in
    let code = Array.unsafe_get machine.frame_codes caller in
    let pc = Array.unsafe_get machine.frame_pcs caller in
    let base = Array.unsafe_get machine.frame_bases caller in
    let back = with_result machine (Array.unsafe_get machine.frame_results caller) value in
    back.depth <- caller;
    back.code <- code;
    back.pc <- pc;
    back.base <- base;
    back
  end

(* Handlers *)

(* A try's handler at handler_pc, kept with the machine's depth, code,
   base and top. *)
let handler_entered (machine : machine) ~(handler_pc : int) (kind : Bytecode.handling) : machine =
  let waiting = { depth = machine.depth; code = machine.code; pc = handler_pc; base = machine.base; top = machine.top; kind } in
  let count = machine.handler_count in
  if count = Array.length machine.handlers then begin
    let grown = Array.make (2 * count) waiting in
    Array.blit machine.handlers 0 grown 0 count;
    machine.handlers <- grown
  end;
  Array.unsafe_set machine.handlers count waiting;
  machine.handler_count <- count + 1;
  machine

(* A throw in flight caught by the innermost handler at depth floor or
   deeper: its frame back, the stack cut to its top, and the thrown value
   pushed (a finally's handler gets the throw's line and column under it).
   With no such handler the throw goes on. *)
let caught (machine : machine) ~(floor : int) : machine =
  match machine.status with
  | Run_status.Thrown { value; place } when machine.handler_count > 0 ->
    let handler = Array.unsafe_get machine.handlers (machine.handler_count - 1) in
    if handler.depth < floor then machine
    else begin
      machine.status <- Run_status.caught machine.status;
      machine.handler_count <- machine.handler_count - 1;
      machine.depth <- handler.depth;
      machine.code <- handler.code;
      machine.pc <- handler.pc;
      machine.base <- handler.base;
      let cleared = dropped machine (U64.minus machine.top handler.top) in
      match handler.kind with
      | Bytecode.Catching -> pushed cleared value
      | Bytecode.Finishing ->
        let line = pushed cleared (Heap.Number (U64.to_f64 place.line)) in
        pushed (pushed line (Heap.Number (U64.to_f64 place.column))) value
    end
  | Run_status.Thrown _ -> machine
  | Run_status.Running | Run_status.Finished | Run_status.Faulted _ ->
    Crash.crash "Machine.caught: a handler catches only a throw in flight"

(* Starting: the session's one record. *)

let started ~(store : Heap_store.t) ~(builtins : Heap.value Rlist.t) ~(main : int) ~(schedule : schedule)
    ~(step_limit : int) ~(effect_limit : int) : machine =
  let due = match schedule with
    | Doubling -> Doubling_at Collector.least_threshold
    | Every_allocation -> Every_allocation_since (Heap_store.allocation_mark store)
  in
  let no_handler = { depth = 0; code = 0; pc = 0; base = 0; top = 0; kind = Bytecode.Catching } in
  { store; stack = Array.make stack_start_capacity Heap.Undefined; top = 0;
    frame_codes = Array.make frames_start_capacity 0; frame_pcs = Array.make frames_start_capacity 0;
    frame_bases = Array.make frames_start_capacity 0; frame_results = Array.make frames_start_capacity 0; depth = 0;
    handlers = Array.make handlers_start_capacity no_handler; handler_count = 0;
    events = Events.at_start; code = main; pc = 0; base = 0; builtins; collecting = { due; collections = 0 };
    status = Run_status.running; steps = 0; effects = 0; budget = { step_limit; effect_limit; budgeted = The_program };
    turtle = Canvas.turtle_start }

(* Registers *)

let code (machine : machine) : int = machine.code
let pc (machine : machine) : int = machine.pc
let depth (machine : machine) : int = machine.depth
let top (machine : machine) : int = machine.top

let with_pc (machine : machine) (pc : int) : machine =
  machine.pc <- pc;
  machine

let advanced (machine : machine) : machine =
  machine.pc <- U64.plus machine.pc 1;
  machine

let builtin_at (machine : machine) (index : int) : Heap.value =
  match Rlist.get machine.builtins index with
  | Ok value -> value
  | Error _ -> Crash.crash "Machine.builtin_at: Resolve places a builtin the library has"

(* A try left without a throw: its handler goes. *)
let handler_left (machine : machine) : machine =
  machine.handler_count <- U64.minus machine.handler_count 1;
  machine

(* Status *)

let status (machine : machine) : Run_status.t = machine.status

let with_thrown (machine : machine) (throw : Run_status.throw) : machine =
  machine.status <- Run_status.thrown machine.status throw;
  machine

let finished (machine : machine) : machine =
  machine.status <- Run_status.finished machine.status;
  machine

let resumed_for_events (machine : machine) : machine =
  machine.status <- Run_status.resumed_for_events machine.status;
  machine

(* Budgets *)

let steps (machine : machine) : int = machine.steps
let collections (machine : machine) : int = machine.collecting.collections

let budgeted_for (machine : machine) (budgeted : budgeted) : machine =
  machine.budget <- { machine.budget with budgeted };
  machine

let is_effect_budget_spent (machine : machine) : bool = U64.is_gte machine.effects machine.budget.effect_limit

let with_effects_fault (machine : machine) : machine =
  with_fault machine (past_budget_text (budgeted_text machine.budget.budgeted) machine.budget.effect_limit "effects")

let effect_counted (machine : machine) : machine =
  machine.effects <- U64.plus machine.effects 1;
  machine

(* A tick's fresh budget: no steps or effects counted, and these limits. *)
let with_limits (machine : machine) ~(steps : int) ~(effects : int) : machine =
  machine.steps <- 0;
  machine.effects <- 0;
  machine.budget <- { machine.budget with step_limit = steps; effect_limit = effects };
  machine

let with_callbacks_fault (machine : machine) ~(limit : int) : machine =
  with_fault machine (past_budget_text "the program" limit "timer callbacks")

(* Events and the turtle *)

let events (machine : machine) : Events.queue = machine.events

let with_events (machine : machine) (events : Events.queue) : machine =
  machine.events <- events;
  machine

let turtle (machine : machine) : Canvas.turtle = machine.turtle

let with_turtle (machine : machine) (turtle : Canvas.turtle) : machine =
  machine.turtle <- turtle;
  machine
