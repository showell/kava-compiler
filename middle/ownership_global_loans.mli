type t

val made :
  statements:Ast.statement list ->
  uses:Global_uses.t ->
  is_owned_at:(int -> bool) ->
  is_changing:(string -> bool) ->
  is_builtin_method:(string -> bool) ->
  argument_hold:(int -> Kava_types.hold) ->
  t

val is_loan : t -> function_at:Source_position.t -> Binding.t -> bool

val function_entered : t -> Source_position.t -> string option
val function_left : t -> string option -> unit

val handed_inside_noted : t -> Binding.t -> name:string -> at:Source_position.t -> into:Ownership_facts.into -> bool

val hooks : t -> Ownership_paths.loan_hooks

val refusal :
  t ->
  is_builtin_method:(string -> bool) ->
  argument_hold:(int -> Kava_types.hold) ->
  handovers:Ownership_facts.handover list ->
  Ast.statement list ->
  Refusal.t option
