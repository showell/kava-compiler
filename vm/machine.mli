(* The VM's machine: registers, the value stack, frames and handlers, the
   heap's store, the events, the budgets and the turtle. Abstract and
   mutable: an operation that gives a machine consumes and mutates the one
   it was given, and gives that same machine back. Callers use it
   linearly: after an operation, read only the machine it gave. A value
   read before it (value_at, events, top_values, a cell's array items)
   keeps what it held; the store does not (store gives the machine's one
   mutable Heap_store.t, so a read through it sees the operation's writes),
   and neither does an object's properties. Any read through the machine
   sees the operation's writes. Nothing compares two machines or keeps one
   to roll back to. *)

open Roc

type machine

type budgeted = The_program | Frame_call | Timer_callback | Click_handler | Collect_handler
type schedule = Doubling | Every_allocation
type placed = { machine : machine; id : int }
type collected = { machine : machine; heard : Canvas.sweep }

val started :
  store:Heap_store.t -> builtins:Heap.value Rlist.t -> main:int -> schedule:schedule -> step_limit:int ->
  effect_limit:int -> machine

val code_of : Bytecode.program -> int -> Bytecode.code
(* The program's code by number; crashes on a number it lacks. *)

(* Registers *)

val code : machine -> int
val pc : machine -> int
val depth : machine -> int
val top : machine -> int
val with_pc : machine -> int -> machine
val advanced : machine -> machine
(* pc + 1. *)

val builtin_at : machine -> int -> Heap.value
(* The library's builtin at Resolve's index. *)

(* The value stack; depths count from the top, 1 = the top *)

val pushed : machine -> Heap.value -> machine
val pushed_number : machine -> float -> machine
(* The number pushed; the stack may hold it unboxed, which no reader sees:
   value_at and every other read give a Heap.Number. *)
val pushed_values : machine -> Heap.value Rlist.t -> machine
val pushed_undefined : machine -> int -> machine
val value_at : machine -> int -> Heap.value
val with_value_at : machine -> int -> Heap.value -> machine
val dropped : machine -> int -> machine
val with_result : machine -> int -> Heap.value -> machine
(* Everything from the place up dropped, then the value pushed there. *)
val replaced : machine -> int -> Heap.value -> machine
(* The top count values dropped, then the value pushed. *)
val duplicated : machine -> machine
val duplicated_pair : machine -> machine
val nipped : machine -> machine
val swapped : machine -> machine
val rotated : machine -> machine
val slot_value : machine -> int -> Heap.value
val with_slot : machine -> int -> Heap.value -> machine
val slot_pushed : machine -> int -> machine
(* A copy of the frame's slot pushed. *)
val slot_stored : machine -> int -> machine
(* The top value copied to the frame's slot, and kept on top. *)
val local_set : machine -> int -> machine
(* The top value moved to the frame's slot. *)

(* The number operations: no Heap.value built for a number they read or
   write. Each answers false, the machine untouched, when it does not
   apply, and the caller takes the general path. *)

val numbers_combined : machine -> Ast.binary_operator -> bool
(* The top two values replaced by their answer when both are numbers and
   the operator is + - * / or a comparison: Value_rules.binary's answer. *)
val local_number_stepped : machine -> int -> Bytecode.update -> bool
(* `++` or `--` on the frame's slot when it holds a number: the slot
   stepped and the answer pushed, as Instructions.local_updated does. *)
val index_at : machine -> int -> int
(* The array position the value at depth names (Value_rules.index_of's),
   or -1 when it names none. *)
val top_values : machine -> int -> Heap.value Rlist.t
(* The top count values as a list, for a cell that keeps them. *)
val builtin_arguments : machine -> int -> Builtin_arguments.t

(* Frames and handlers *)

val frame_entered : machine -> code:int -> base:int -> result_at:int -> machine
val frame_returned : machine -> machine
(* At depth 0 the run is finished; else the top value goes to the caller's
   result_at. *)
val handler_entered : machine -> handler_pc:int -> Bytecode.handling -> machine
val handler_left : machine -> machine
val caught : machine -> floor:int -> machine
(* A throw in flight caught by the innermost handler at depth floor or
   deeper, else left in flight; crashes unless a throw is in flight. *)

(* Status *)

val status : machine -> Run_status.t
val is_running : machine -> bool
val with_fault : machine -> Rstr.t -> machine
val with_thrown : machine -> Run_status.throw -> machine
val with_error : machine -> Heap.error_name -> Rstr.t -> Lexer.source_position -> machine
(* An error made and thrown; crashes unless running. *)
val finished : machine -> machine
val resumed_for_events : machine -> machine

(* Budgets *)

val stepped : machine -> machine
(* Faults past the step budget; else counts one step. *)
val steps : machine -> int
val budgeted_for : machine -> budgeted -> machine
val is_effect_budget_spent : machine -> bool
val with_effects_fault : machine -> machine
val effect_counted : machine -> machine
val with_limits : machine -> steps:int -> effects:int -> machine
(* A fresh budget: no steps or effects counted, and these limits. *)
val with_callbacks_fault : machine -> limit:int -> machine

(* The heap *)

val store : machine -> Heap_store.t
val with_store : machine -> Heap_store.t -> machine
val placed : machine -> Heap.cell -> placed
val allocated : machine -> Heap.cell -> machine
(* Places the cell and pushes its reference. *)
val box_of : machine -> int -> int
val box_cell : machine -> int -> Heap.cell
(* The box's cell: a Heap.Variable or a Heap.Unready_variable; crashes on
   any other. *)
val with_box : machine -> int -> Heap.value -> machine

(* The rules' door *)

val rules_view : machine -> Value_rules.machine
(* The machine's store and a running status. *)
val with_rules : machine -> Value_rules.machine -> machine
(* The rules' store taken back. *)
val with_rule_answer : machine -> Value_rules.got -> int -> machine
(* The rules' store, then their value at the place while running, else
   their fault or throw. *)

(* Collection *)

val is_collection_due : machine -> bool
val collected : machine -> collected
val with_collection_heard : machine -> Canvas.sweep -> machine
val live_count : machine -> int
val collections : machine -> int

(* The cells the builtins took before the first step. *)
val start_up_cells : machine -> int

(* Events and the turtle *)

val events : machine -> Events.queue
val with_events : machine -> Events.queue -> machine
val turtle : machine -> Canvas.turtle
val with_turtle : machine -> Canvas.turtle -> machine
