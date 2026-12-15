(* What typing holds at an operator or a call: its operands converted as
   Coercions allows. Roc oracle: KavaTypingArguments. *)

val texts_coerced :
  Typing_state.t ->
  site:Coercions.conversion ->
  operands:((unit -> string) * Known.known) list ->
  at:Lexer.source_position -> unit
val operands_coerced :
  Typing_state.t ->
  site:Coercions.conversion ->
  operands:(Ast.expression * Known.known) list ->
  at:Lexer.source_position -> unit
