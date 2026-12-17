(* What a way through the program knows for the ownership rules: each
   variable's state on a path, two ways joined where they meet, a loop's
   head settled and a `catch`'s start; and what the walk gathers whatever
   way it takes. Roc oracle: KavaOwnershipPaths and KavaOwnershipTypes
   (kava/roc/KavaOwnershipPaths.roc, KavaOwnershipTypes.roc).

   A variable is its binding (docs/MIDDLE_TYPES.md, F7): Resolve gives it,
   so no walk keeps a scope stack to place a name. A scope is its node's
   base and its names' count: its bindings are the [count] from [base]. *)

(* Spent at a line, or maybe spent (on some way here) at a line; the line is
   for messages. *)
type status = Live | Spent of int | Maybe_spent of int

(* The container an item is lent by: its name, for messages, and its
   binding, which says which container it is. *)
type container = { name : string; binding : Binding.t }

(* How a variable is held; [Part] is an item lent by a container, a loop's
   item or a callback's parameter over its items. *)
type mode = Plain | Owned | Owned_const | In_out | Lent_parameter | Part of container

(* The code a variable belongs to: the top level, or a function, by its
   number (F2), unique in the program. *)
type owner = Top_level | In_function of Ast.function_number

(* A variable the path tracks: its binding, name, hold, status, the code it
   belongs to and its declared type. *)
type tracked = { binding : Binding.t; name : string; mode : mode; status : status; owner : owner; shape : Kava_types.shape option }

type path

(* Whether a type's values are never changed in place: a number, a string,
   a boolean or a bigint. *)
val is_value : Kava_types.shape option -> bool

val empty_path : path

(* A scope a node opens: its base and how many names it declares. *)
type scope = { base : Binding.t; count : int }

(* A function the program declares, by its binding: its name and its
   parameters' holds. *)
type callee = {
  name : string;
  holds : Ownership_facts.parameter_hold list;
  shapes : Kava_types.shape option list;
  result : Ownership_facts.result;
  signed : Kava_types.shape option list option;  (* the written parameters' types, when the function has a signature *)
}

(* What the walk gathers whatever way it takes: one record for the whole
   walk, never forked, since every branch hands it on to the next. *)
type gathered

(* Where the walk stands: what it gathers, the code it is in, the bases
   of the scopes with names open around it (each base its first binding's
   id, so no two share one), and the result its function declares (None at
   the top level). *)
type walk = private { gathered : gathered; function_scope : owner; open_scopes : Set.Make(Int).t; result : Ownership_facts.result option }

(* The walk at a place: its path, and where it stands. *)
type flow = { path : path; walk : walk }

type jump_kind = Breaks | Continues
type jump = { kind : jump_kind; label : Ast.label option; path : path }

(* Where a statement leaves: the path that falls out of it, if any, and its
   jumps, in order. *)
type out = { falls : path option; jumps : jump list }

(* One pass of a loop from its head: the paths that leave the loop, those
   that come back to its head, and how the pass ended. *)
type pass = { leaving_paths : path list; back_paths : path list; out : out }

(* The walk at a program's start: nothing gathered, at the top level, no
   scope open. [binding_count] is the program's (Resolve's); [classes] are
   its classes as A1's allow-list reads them. *)
val started : Ownership_facts.facts -> classes:Ownership_classes.t -> binding_count:int -> walk

val facts : walk -> Ownership_facts.facts

(* The walk inside a scope: the scope open, its bindings known as its. *)
val scope_entered : walk -> scope -> walk

(* The walk inside the function of this number, whose result is [result]. *)
val in_function : walk -> Ast.function_number -> result:Ownership_facts.result -> walk

val classes : walk -> Ownership_classes.t

(* A for-of loop's item, by its variable, and its loop's iterable; and the
   iterable of the loop whose item a variable is (spelled only by a
   refusal). *)
val add_loop_item : walk -> Binding.t -> Ast.expression -> unit
val loop_item : walk -> Binding.t -> Ast.expression option

(* A variable's type as declared, or as a literal array of numbers or of
   strings starts it, noted; and read. *)
val add_declared_shape : walk -> Binding.t -> Kava_types.shape -> unit
val declared_shape : walk -> Binding.t -> Kava_types.shape option

(* A variable a `new Map(...)` of no declared type starts, noted; and
   whether a variable is one. *)
val add_untyped_map : walk -> Binding.t -> unit
val is_untyped_map : walk -> Binding.t -> bool

(* A variable whose type is written where it is declared, noted; and
   whether a variable is one. *)
val add_declared_typed : walk -> Binding.t -> unit
val is_declared_typed : walk -> Binding.t -> bool

(* A function's parameter's variable, noted; and whether a variable is one. *)
val add_parameter : walk -> Binding.t -> unit
val is_parameter : walk -> Binding.t -> bool

(* Q8 (Steve, 2026-12-17): the program's own top-level declarations, by
   their names' places, made once and so left alone; a plain name given an
   `): own` result, noted (the first in written order is kept); and that
   first, which Ownership refuses once the walk has refused nothing else. *)
val add_made_once : walk -> Lexer.source_position -> unit
val is_made_once : walk -> Lexer.source_position -> bool
val plain_bound_noted : walk -> Lexer.source_position -> string -> unit
val plain_bound : walk -> (Lexer.source_position * string) option

(* Global loans (Steve, 2026-12-17): a top-level function's read of a
   top-level owned variable is a loan for the program's whole run, not a
   capture. Ownership notes the program's top-level function declarations
   (by their definitions' places) and its top-level owned variables before
   the walk. *)
val add_top_function : walk -> Lexer.source_position -> unit
val add_top_variable : walk -> Binding.t -> unit

(* Whether the function defined at [at], named [function_name], reading
   the outer variable [binding], is a global loan: a top-level function
   and a top-level variable. A loan is noted, the first function by name. *)
val global_loan : walk -> Lexer.source_position -> function_name:string -> Binding.t -> bool

(* The first top-level function that reads [binding], when one does. *)
val global_lender : walk -> Binding.t -> string option

(* Whether a function defined at this place is a top-level declaration,
   and whether a variable is a top-level owned one. *)
val is_top_function : walk -> Lexer.source_position -> bool
val is_top_variable : walk -> Binding.t -> bool

(* The top-level function whose body the walk is in (set by
   [top_function_opened] as its body is walked, None outside one). *)
val open_top_function : walk -> string option
val top_function_opened : walk -> string option -> unit

(* A top-level variable handed over (or returned, [is_returned]) at [at]
   in the top-level function [function_name]: a global loan's, refused
   after the walk whatever the order of the lines. In written order. *)
val handed_in_top_function : walk -> Lexer.source_position -> name:string -> function_name:string -> is_returned:bool -> unit
val handed_in_top_functions : walk -> (Lexer.source_position * string * string * bool) list

val tracked : path -> Binding.t -> tracked option
val with_tracked : path -> tracked -> path

val status_join : status -> status -> status

(* Two ways met: each variable spent on both is spent, one spent on one of
   them only maybe spent; a variable on both keeps the left's record. *)
val join : path -> path -> path
val join_all : path -> path list -> path

(* The paths joined, or None when there are none. *)
val join_falls : path list -> path option

(* Whether two paths track the same variables with the same statuses. *)
val is_same : path -> path -> bool

(* The out without the variables of [scope], which it has left. *)
val prune_out : out -> scope -> out

val falling : flow -> out

(* The flow a statement after [out] starts from, when one falls there. *)
val next_flow : out -> walk -> flow option

(* The flow with the variable spent at [line], on its path and among those
   spent anywhere. *)
val spend : flow -> tracked -> line:int -> flow

(* The path with the variable live again: given a new value. *)
val renew : path -> Binding.t -> path

(* Two ways an expression may take, joined: [other]'s, its path joined. *)
val either : flow -> flow -> flow

val falls_paths : out -> path list

val continue_paths : int list -> jump list -> path list
val jumps_kept : int list -> jump list -> jump list

(* A loop, its head's path settled: [pass] walks one pass from the head to
   the head again. Each pass starts from the moves and takes gathered at
   entry, since it meets the same ones again. *)
val loop_out : entry:flow -> labels:int list -> pass:(flow -> pass) -> out

(* How many variables have been spent anywhere so far: a `try` notes it
   before its block. *)
val spent_count : walk -> int

(* Where a `catch` starts: any way out of its block, and each variable
   spent in it since [spent_before] (of a scope still open at the `try`)
   maybe spent, since a throw may come from anywhere in it. *)
val caught_path : tried:out -> flow:flow -> spent_before:int -> path

(* The gathered moves, appends and takes, and the holds and handovers,
   each once. *)
val add_move : walk -> Lexer.source_position -> unit
val add_append : walk -> Ownership_facts.append -> unit
val add_take : walk -> Ownership_facts.take -> unit

(* Every spend of an owned variable (Owned, Owned_const) so far, its
   variable and line, in order, from [spend]'s own record. *)
val owned_spends : walk -> (Binding.t * int) list

(* A variable's proved hold (Owned, Owned_const, In_out, Lent_parameter),
   noted once; Plain and Part are no proved hold and are not noted. *)
val add_held : walk -> tracked -> unit

(* An owned variable handed over at [at], into [into], noted once. *)
val add_handover : walk -> tracked -> at:Lexer.source_position -> Ownership_facts.into -> unit
val found : walk -> Ownership_facts.found

(* An accepted item loan's item read, and an item read passed bare to a
   `lent` parameter, by the offset of its `[`. *)
val add_loan : walk -> int -> unit
val add_bare_item : walk -> int -> unit

(* The functions the program declares, by binding. *)
val add_callee : walk -> Binding.t -> callee -> unit
val callee : walk -> Binding.t -> callee option

(* The functions' parameters' holds matched to a function, by offset. *)
val add_matched : walk -> int -> unit
val is_matched : walk -> int -> bool

(* The variables of outer functions a function's body uses, in the order
   first used: [capture] notes one in the innermost function's frame;
   [captures_entered] opens a frame for a function's body and
   [captures_left] closes it, giving its variables in order. *)
val capture : walk -> Binding.t -> unit
val captures_entered : walk -> unit
val captures_left : walk -> Binding.t list
