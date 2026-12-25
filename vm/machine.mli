open Roc

type machine

type budgeted = The_program | Frame_call | Timer_callback | Click_handler | Collect_handler
type schedule = Doubling | Every_allocation
type placed = { machine : machine; id : int }
type collected = { machine : machine; heard : Canvas.sweep }

val program_arguments : machine -> string list

val started :
  store:Heap_store.t -> builtins:Heap.value Rlist.t -> program_arguments:string list -> main:int -> schedule:schedule -> step_limit:int ->
  effect_limit:int -> machine

val code_of : Bytecode.program -> int -> Bytecode.code

val code : machine -> int
val pc : machine -> int
val depth : machine -> int
val top : machine -> int
val with_pc : machine -> int -> machine
val advanced : machine -> machine

val builtin_at : machine -> int -> Heap.value

val pushed : machine -> Heap.value -> machine
val pushed_number : machine -> float -> machine
val pushed_values : machine -> Heap.value Rlist.t -> machine
val pushed_undefined : machine -> int -> machine
val value_at : machine -> int -> Heap.value
val with_value_at : machine -> int -> Heap.value -> machine
val dropped : machine -> int -> machine
val with_result : machine -> int -> Heap.value -> machine
val replaced : machine -> int -> Heap.value -> machine
val duplicated : machine -> machine
val duplicated_pair : machine -> machine
val nipped : machine -> machine
val swapped : machine -> machine
val rotated : machine -> machine
val slot_value : machine -> int -> Heap.value
val with_slot : machine -> int -> Heap.value -> machine
val slot_pushed : machine -> int -> machine
val slot_stored : machine -> int -> machine
val local_set : machine -> int -> machine

val numbers_combined : machine -> Operators.binary_operator -> bool
val local_number_stepped : machine -> int -> Bytecode.update -> bool
val index_at : machine -> int -> int
val top_values : machine -> int -> Heap.value Rlist.t
val builtin_arguments : machine -> int -> Builtin_arguments.t

val frame_entered : machine -> code:int -> base:int -> result_at:int -> machine
val frame_returned : machine -> machine
val handler_entered : machine -> handler_pc:int -> Bytecode.handling -> machine
val handler_left : machine -> machine
val caught : machine -> floor:int -> machine

val status : machine -> Run_status.t
val is_running : machine -> bool
val with_fault : machine -> Rstr.t -> machine
val with_thrown : machine -> Run_status.throw -> machine
val with_error : machine -> Heap.error_name -> Rstr.t -> Source_position.t -> machine
val finished : machine -> machine
val resumed_for_events : machine -> machine

val stepped : machine -> machine
val steps : machine -> int
val budgeted_for : machine -> budgeted -> machine
val is_effect_budget_spent : machine -> bool
val with_effects_fault : machine -> machine
val effect_counted : machine -> machine
val with_limits : machine -> steps:int -> effects:int -> machine
val with_callbacks_fault : machine -> limit:int -> machine

val store : machine -> Heap_store.t
val with_store : machine -> Heap_store.t -> machine
val placed : machine -> Heap.cell -> placed
val allocated : machine -> Heap.cell -> machine
val box_of : machine -> int -> int
val box_cell : machine -> int -> Heap.cell
val with_box : machine -> int -> Heap.value -> machine

val rules_view : machine -> Value_rules.machine
val with_rules : machine -> Value_rules.machine -> machine
val with_rule_answer : machine -> Value_rules.got -> int -> machine

val is_collection_due : machine -> bool
val collected : machine -> collected
val with_collection_heard : machine -> Canvas.sweep -> machine
val live_count : machine -> int
val collections : machine -> int

val start_up_cells : machine -> int

val events : machine -> Events.queue
val with_events : machine -> Events.queue -> machine
val turtle : machine -> Canvas.turtle
val with_turtle : machine -> Canvas.turtle -> machine
