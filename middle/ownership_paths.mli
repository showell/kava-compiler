type status = Live | Spent of int | Maybe_spent of int

type container = { name : string; binding : Binding.t }

type mode = Plain | Owned | Owned_const | In_out | Lent_parameter | Part of container

type owner = Top_level | In_function of Ast.function_number

type tracked = { binding : Binding.t; name : string; mode : mode; status : status; owner : owner; shape : Kava_types.shape option }

type path

val is_value : Kava_types.shape option -> bool

val empty_path : path

type scope = { base : Binding.t; count : int }

type callee = {
  name : string;
  holds : Ownership_facts.parameter_hold list;
  shapes : Kava_types.shape option list;
  result : Ownership_facts.result;
  signed : Kava_types.shape option list option;
}

type gathered

type walk = private { gathered : gathered; function_scope : owner; open_scopes : Set.Make(Int).t; result : Ownership_facts.result option }

type flow = { path : path; walk : walk }

type jump_kind = Breaks | Continues
type jump = { kind : jump_kind; label : Ast.label option; path : path }

type out = { falls : path option; jumps : jump list }

type pass = { leaving_paths : path list; back_paths : path list; out : out }

type loan_hooks = {
  loan_of_read : function_at:Lexer.source_position -> Binding.t -> bool;
  function_entered : Lexer.source_position -> string option;
  function_left : string option -> unit;
  handed_inside : Binding.t -> name:string -> at:Lexer.source_position -> into:Ownership_facts.into -> bool;
}

val loanless_hooks : loan_hooks

val started : Ownership_facts.facts -> classes:Ownership_classes.t -> loan_hooks:loan_hooks -> binding_count:int -> walk

val facts : walk -> Ownership_facts.facts

val scope_entered : walk -> scope -> walk

val in_function : walk -> Ast.function_number -> result:Ownership_facts.result -> walk

val classes : walk -> Ownership_classes.t

val add_loop_item : walk -> Binding.t -> Ast.expression -> unit
val loop_item : walk -> Binding.t -> Ast.expression option

val add_declared_shape : walk -> Binding.t -> Kava_types.shape -> unit
val declared_shape : walk -> Binding.t -> Kava_types.shape option

val add_untyped_map : walk -> Binding.t -> unit
val is_untyped_map : walk -> Binding.t -> bool

val add_declared_typed : walk -> Binding.t -> unit
val is_declared_typed : walk -> Binding.t -> bool

val add_parameter : walk -> Binding.t -> unit
val is_parameter : walk -> Binding.t -> bool

val add_made_once : walk -> Lexer.source_position -> unit
val is_made_once : walk -> Lexer.source_position -> bool
val plain_bound_noted : walk -> Lexer.source_position -> string -> unit
val plain_bound : walk -> (Lexer.source_position * string) option

val loan_hooks : walk -> loan_hooks

val tracked : path -> Binding.t -> tracked option
val with_tracked : path -> tracked -> path

val status_join : status -> status -> status

val join : path -> path -> path
val join_all : path -> path list -> path

val join_falls : path list -> path option

val is_same : path -> path -> bool

val prune_out : out -> scope -> out

val falling : flow -> out

val next_flow : out -> walk -> flow option

val spend : flow -> tracked -> line:int -> flow

val renew : path -> Binding.t -> path

val either : flow -> flow -> flow

val falls_paths : out -> path list

val continue_paths : int list -> jump list -> path list
val jumps_kept : int list -> jump list -> jump list

val loop_out : entry:flow -> labels:int list -> pass:(flow -> pass) -> out

val spent_count : walk -> int

val caught_path : tried:out -> flow:flow -> spent_before:int -> path

val add_move : walk -> Lexer.source_position -> unit
val add_append : walk -> Ownership_facts.append -> unit
val add_take : walk -> Ownership_facts.take -> unit

val owned_spends : walk -> (Binding.t * int) list

val add_held : walk -> tracked -> unit

val add_handover : walk -> tracked -> at:Lexer.source_position -> Ownership_facts.into -> unit
val found : walk -> Ownership_facts.found

val add_loan : walk -> int -> unit
val add_bare_item : walk -> int -> unit

val add_callee : walk -> Binding.t -> callee -> unit
val callee : walk -> Binding.t -> callee option

val add_matched : walk -> int -> unit
val is_matched : walk -> int -> bool

val capture : walk -> Binding.t -> unit
val captures_entered : walk -> unit
val captures_left : walk -> Binding.t list
