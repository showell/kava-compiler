(* Global loans (Steve, 2026-12-17): the rule's one home (its header says
   what it judges). A top-level function's read of a top-level owned
   variable is a loan for the program's whole run, not a capture. *)

type t

(* The facts of a program's top-level [statements], before the walk: its
   top-level functions and owned variables ([is_owned_at], by a name's
   offset), which functions read each variable (its lenders, [uses]: the
   program's Global_uses, the one home of what a function names), and which may
   change it, themselves (Ownership_freeze.changes, through any route a
   change may reach it by, a loop's or a callback's item included) or
   through the calls they make ([is_changing]: a
   method that changes what it is called on; [is_builtin_method]: a method
   no program function answers; [argument_hold]: an argument's hold, by its
   first token's offset). *)
val made :
  statements:Ast.statement list ->
  uses:Global_uses.t ->
  is_owned_at:(int -> bool) ->
  is_changing:(string -> bool) ->
  is_builtin_method:(string -> bool) ->
  argument_hold:(int -> Kava_types.hold) ->
  t

(* Whether the read of [binding] by the function defined at [function_at]
   is a loan: a top-level function and a top-level owned variable. *)
val is_loan : t -> function_at:Lexer.source_position -> Binding.t -> bool

(* The walk entering the function defined at this place, giving the
   function it was in, which [function_left] restores. *)
val function_entered : t -> Lexer.source_position -> string option
val function_left : t -> string option -> unit

(* Whether [binding], handed over at [at] into [into], is a top-level owned
   variable handed over inside a top-level function: noted, refused by
   [refusal] whatever the order of the lines. *)
val handed_inside_noted : t -> Binding.t -> name:string -> at:Lexer.source_position -> into:Ownership_facts.into -> bool

(* The hooks the walk is given (Ownership_paths.loan_hooks): [is_loan],
   [function_entered], [function_left], [handed_inside_noted]. *)
val hooks : t -> Ownership_paths.loan_hooks

(* The rule's refusal after the walk, the first in written order: a loaned
   variable's handover, return or capture ([handovers], the walk's, and
   those noted inside functions), and a loan of a loaned variable, or of a
   part of it, across a call that may reach a function changing it. *)
val refusal :
  t ->
  is_builtin_method:(string -> bool) ->
  argument_hold:(int -> Kava_types.hold) ->
  handovers:Ownership_facts.handover list ->
  Ast.statement list ->
  Refusal.t option
