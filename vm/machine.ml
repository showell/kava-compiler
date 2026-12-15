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
   and stay in this file. A number on the stack may be held unboxed: its
   slot holds [unboxed_number_mark] and its float is numbers' slot at the
   same index (see "The number slots" below). *)
type machine = {
  mutable store : Heap_store.t;
  mutable stack : Heap.value array;
  mutable numbers : float array;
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
  (* The cells the builtins took before the first step, all live for the
     whole run (the builtins are roots, their properties unwritable). The
     doubling schedule counts the program's cells alone, so a new builtin
     moves no program's collections. *)
  start_up_cells : int;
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

(* The value stack: the arrays' one home. Every read and write of a slot
   goes through stack_value, stack_written and the copies below, which
   crash outside [0, top), and only room_pushed grows them. *)

let stack_start_capacity : int = 256

(* The number slots. A number the stack holds unboxed: its slot in stack
   holds this mark, and its float is numbers' slot at the same index (a
   float array, so ocamlopt keeps it unboxed). The VM's number operations
   below (pushed_number, numbers_combined, local_number_stepped, index_at)
   read and write numbers' floats with no Heap.value built, and stack_value,
   the one reader for everything else, boxes a marked slot into a
   Heap.Number (once: the box replaces the mark). The mark is made here and
   no reader gives it out, so no other value is it. numbers' slots under an
   unmarked slot hold nothing anyone reads. *)
let unboxed_number_mark : Heap.value = Heap.Number (Sys.opaque_identity Float.nan)

let stack_value (machine : machine) (index : int) (crash_text : Rstr.t) : Heap.value =
  if index >= 0 && index < machine.top then begin
    let value = Array.unsafe_get machine.stack index in
    if value != unboxed_number_mark then value
    else begin
      let boxed = Heap.Number (Array.unsafe_get machine.numbers index) in
      Array.unsafe_set machine.stack index boxed;
      boxed
    end
  end
  else Crash.crash crash_text

let stack_written (machine : machine) (index : int) (value : Heap.value) (crash_text : Rstr.t) : unit =
  if index >= 0 && index < machine.top then Array.unsafe_set machine.stack index value else Crash.crash crash_text

(* A slot's value, boxed or marked, and its float copied to another slot:
   both inside [0, top), which the callers check. *)
let slot_copied (machine : machine) ~(from : int) ~(into : int) : unit =
  Array.unsafe_set machine.stack into (Array.unsafe_get machine.stack from);
  Array.unsafe_set machine.numbers into (Array.unsafe_get machine.numbers from)

let is_inside (machine : machine) (index : int) : bool = index >= 0 && index < machine.top

(* One more slot on top, the arrays grown when full; gives its index. The
   caller writes it. *)
let room_pushed (machine : machine) : int =
  let top = machine.top in
  if top = Array.length machine.stack then begin
    let grown = Array.make (2 * top) Heap.Undefined in
    Array.blit machine.stack 0 grown 0 top;
    machine.stack <- grown;
    let grown_numbers = Array.make (2 * top) 0.0 in
    Array.blit machine.numbers 0 grown_numbers 0 top;
    machine.numbers <- grown_numbers
  end;
  machine.top <- top + 1;
  top

let pushed (machine : machine) (value : Heap.value) : machine =
  let at = room_pushed machine in
  Array.unsafe_set machine.stack at value;
  machine

(* A number pushed unboxed. *)
let pushed_number (machine : machine) (number : float) : machine =
  let at = room_pushed machine in
  Array.unsafe_set machine.stack at unboxed_number_mark;
  Array.unsafe_set machine.numbers at number;
  machine

(* A copy of the slot at index pushed, unboxed if it is. *)
let pushed_copy (machine : machine) (index : int) (crash_text : Rstr.t) : machine =
  if not (is_inside machine index) then Crash.crash crash_text;
  let at = room_pushed machine in
  slot_copied machine ~from:index ~into:at;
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

(* with_result with the top value, unboxed if it is. *)
let with_top_result (machine : machine) (place : int) : machine =
  let from = machine.top - 1 in
  if place >= 0 && place < from then begin
    slot_copied machine ~from ~into:place;
    dropped machine (from - place)
  end
  else if place = from then machine
  else with_result machine place (stack_value machine from "Machine.with_top_result: a value on the stack")

let replaced (machine : machine) (count : int) (value : Heap.value) : machine =
  let place = U64.minus machine.top count in
  with_result machine place value

let duplicated (machine : machine) : machine =
  pushed_copy machine (machine.top - 1) "Machine.duplicated: a value on the stack"

let duplicated_pair (machine : machine) : machine =
  let lower = machine.top - 2 in
  let pushing = pushed_copy machine lower "Machine.duplicated_pair: two values on the stack" in
  pushed_copy pushing (lower + 1) "Machine.duplicated_pair: two values on the stack"

let nipped (machine : machine) : machine = with_top_result machine (U64.minus machine.top 2)

(* The slots at lower and upper exchanged, unboxed numbers and all. *)
let exchanged (machine : machine) ~(lower : int) ~(upper : int) (crash_text : Rstr.t) : unit =
  if not (is_inside machine lower && is_inside machine upper) then Crash.crash crash_text;
  let value = Array.unsafe_get machine.stack lower in
  let number = Array.unsafe_get machine.numbers lower in
  slot_copied machine ~from:upper ~into:lower;
  Array.unsafe_set machine.stack upper value;
  Array.unsafe_set machine.numbers upper number

let swapped (machine : machine) : machine =
  let top = machine.top in
  exchanged machine ~lower:(top - 2) ~upper:(top - 1) "Machine.swapped: two values on the stack";
  machine

(* first, second, third (third the top) become second, third, first. *)
let rotated (machine : machine) : machine =
  let top = machine.top in
  let crash_text = "Machine.rotated: three values on the stack" in
  exchanged machine ~lower:(top - 3) ~upper:(top - 2) crash_text;
  exchanged machine ~lower:(top - 2) ~upper:(top - 1) crash_text;
  machine

let slot_value (machine : machine) (slot : int) : Heap.value =
  stack_value machine (machine.base + slot) "Machine.slot_value: a slot of the frame"

let with_slot (machine : machine) (slot : int) (value : Heap.value) : machine =
  stack_written machine (machine.base + slot) value "Machine.with_slot: a slot of the frame";
  machine

let slot_pushed (machine : machine) (slot : int) : machine =
  pushed_copy machine (machine.base + slot) "Machine.slot_pushed: a slot of the frame"

(* The top value copied to the frame's slot, and kept on top. *)
let slot_stored (machine : machine) (slot : int) : machine =
  let into = machine.base + slot in
  let from = machine.top - 1 in
  if not (is_inside machine into && is_inside machine from) then
    Crash.crash "Machine.slot_stored: a slot of the frame and a value on the stack";
  slot_copied machine ~from ~into;
  machine

let local_set (machine : machine) (slot : int) : machine = dropped (slot_stored machine slot) 1

(* The number operations. Each reads its operands' floats from numbers and
   writes its answer there, unboxed, so no float crosses a call (ocamlopt
   boxes a float passed to or given by a function it does not inline, and
   the dev build inlines nothing across modules). *)

(* Whether the slot at index (inside [0, top)) holds a number; a boxed one's
   float is written to numbers' slot there, so either way numbers holds it. *)
let is_number_ready (machine : machine) (index : int) : bool =
  let value = Array.unsafe_get machine.stack index in
  if value == unboxed_number_mark then true
  else
    match value with
    | Heap.Number number ->
      Array.unsafe_set machine.numbers index number;
      true
    | _ -> false

(* The shared Boolean values, so an answer allocates nothing. *)
let truth_value (truth : bool) : Heap.value = if truth then Heap.Boolean true else Heap.Boolean false

(* The top two values replaced by their answer when both are numbers and
   the operator is + - * / or a comparison; true when they were. The
   answers are Value_rules.binary's for two numbers (IEEE's, in OCaml's
   float operators and comparisons: NaN equals nothing, -0 equals 0); an
   arithmetic answer is left unboxed. *)
let numbers_combined (machine : machine) (operator : Ast.binary_operator) : bool =
  let right = machine.top - 1 in
  let left = right - 1 in
  let is_combined_here =
    match operator with
    | Ast.Add | Ast.Subtract | Ast.Multiply | Ast.Divide | Ast.Less | Ast.Less_or_equal | Ast.Greater
    | Ast.Greater_or_equal | Ast.Strict_equal | Ast.Strict_not_equal -> true
    | Ast.Remainder | Ast.Power | Ast.Bit_and | Ast.Bit_or | Ast.Bit_exclusive_or | Ast.Shift_left
    | Ast.Shift_right | Ast.Shift_right_unsigned -> false
  in
  if not (is_combined_here && left >= 0 && is_number_ready machine left && is_number_ready machine right) then false
  else begin
    let numbers = machine.numbers in
    let stack = machine.stack in
    let x = Array.unsafe_get numbers left in
    let y = Array.unsafe_get numbers right in
    (match operator with
     | Ast.Add -> Array.unsafe_set numbers left (x +. y); Array.unsafe_set stack left unboxed_number_mark
     | Ast.Subtract -> Array.unsafe_set numbers left (x -. y); Array.unsafe_set stack left unboxed_number_mark
     | Ast.Multiply -> Array.unsafe_set numbers left (x *. y); Array.unsafe_set stack left unboxed_number_mark
     | Ast.Divide -> Array.unsafe_set numbers left (x /. y); Array.unsafe_set stack left unboxed_number_mark
     | Ast.Less -> Array.unsafe_set stack left (truth_value (x < y))
     | Ast.Less_or_equal -> Array.unsafe_set stack left (truth_value (x <= y))
     | Ast.Greater -> Array.unsafe_set stack left (truth_value (x > y))
     | Ast.Greater_or_equal -> Array.unsafe_set stack left (truth_value (x >= y))
     | Ast.Strict_equal -> Array.unsafe_set stack left (truth_value (x = y))
     | Ast.Strict_not_equal -> Array.unsafe_set stack left (truth_value (x <> y))
     | _ -> Crash.crash "Machine.numbers_combined: only the operators it combines");
    ignore (dropped machine 1);
    true
  end

(* `++` or `--` on the frame's slot when it holds a number: the slot
   stepped by the update's delta and the answer pushed (the old number for
   a postfix, the new for a prefix), both unboxed; true when it held a
   number. *)
let local_number_stepped (machine : machine) (slot : int) (step : Bytecode.update) : bool =
  let index = machine.base + slot in
  if not (is_inside machine index) then Crash.crash "Machine.local_number_stepped: a slot of the frame";
  if not (is_number_ready machine index) then false
  else begin
    let old = Array.unsafe_get machine.numbers index in
    let stepped = old +. step.delta in
    Array.unsafe_set machine.numbers index stepped;
    Array.unsafe_set machine.stack index unboxed_number_mark;
    let at = room_pushed machine in
    Array.unsafe_set machine.stack at unboxed_number_mark;
    (match step.fixity with
     | Ast.Prefix -> Array.unsafe_set machine.numbers at stepped
     | Ast.Postfix -> Array.unsafe_set machine.numbers at old);
    true
  end

(* The array position the value at depth names, or -1 when it names none:
   Value_rules.index_of's position. A number names one when it is whole and
   in [0, 2^32 - 1), read from its float here; its position is
   Inspect.position_of_index's (the number, or max_int past the target's
   int). *)
let index_at (machine : machine) (depth : int) : int =
  let index = machine.top - depth in
  if not (is_inside machine index) then Crash.crash "Machine.index_at: the compiler pushes what an instruction takes";
  if is_number_ready machine index then begin
    let number = Array.unsafe_get machine.numbers index in
    if number >= 0.0 && number < 4294967295.0 && Float.trunc number = number then
      if number < Int_bound.float_past_max then int_of_float number else max_int
    else -1
  end
  else
    match Value_rules.index_of (Array.unsafe_get machine.stack index) with
    | Ok position -> position
    | Error _ -> -1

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
    Heap_store.is_free_list_empty machine.store
    && U64.is_gte (U64.minus (Heap_store.cells_issued machine.store) machine.start_up_cells) threshold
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
      (* An unboxed number is no root, and is left unboxed. *)
      let value = Array.unsafe_get machine.stack at in
      if value != unboxed_number_mark then ids := Collector.with_value_root !ids value;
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
    | Doubling_at _ -> Doubling_at (U64.max Collector.least_threshold (U64.times 2 (U64.minus live machine.start_up_cells)))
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

(* The box's cell, read with no option built: a Heap.Variable or a
   Heap.Unready_variable. *)
let box_cell (machine : machine) (box : int) : Heap.cell =
  match Heap_store.cell machine.store box with
  | (Heap.Variable _ | Heap.Unready_variable) as cell -> cell
  | _ -> Crash.crash "Machine.box_cell: a boxed slot holds a box"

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
    let caller = machine.depth - 1 in
    let code = Array.unsafe_get machine.frame_codes caller in
    let pc = Array.unsafe_get machine.frame_pcs caller in
    let base = Array.unsafe_get machine.frame_bases caller in
    let back = with_top_result machine (Array.unsafe_get machine.frame_results caller) in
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
  let machine =
  { store; stack = Array.make stack_start_capacity Heap.Undefined; numbers = Array.make stack_start_capacity 0.0; top = 0;
    frame_codes = Array.make frames_start_capacity 0; frame_pcs = Array.make frames_start_capacity 0;
    frame_bases = Array.make frames_start_capacity 0; frame_results = Array.make frames_start_capacity 0; depth = 0;
    handlers = Array.make handlers_start_capacity no_handler; handler_count = 0;
    events = Events.at_start; code = main; pc = 0; base = 0; builtins; start_up_cells = Heap_store.cells_issued store; collecting = { due; collections = 0 };
    status = Run_status.running; steps = 0; effects = 0; budget = { step_limit; effect_limit; budgeted = The_program };
    turtle = Canvas.turtle_start }
  in
  (* Every start-up cell is reached from the builtins, the roots of the
     whole run, whose properties can't be written: so none is ever freed,
     and the program's counts are the run's less start-up's. A builtin made
     but reached from no global would break both, so it stops here. *)
  let live = live_count machine in
  if live <> machine.start_up_cells then
    Crash.crash
      (Printf.sprintf
         "Machine.started: %d start-up cells but %d of them reached from the builtins: a builtin made at start-up and named by no global would be freed and its cell reused, so the program's counts could not be the run's less start-up's"
         machine.start_up_cells live);
  machine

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
let start_up_cells (machine : machine) : int = machine.start_up_cells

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
