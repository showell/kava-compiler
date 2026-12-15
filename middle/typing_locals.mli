(* An untyped local: its first value's type, the writes held to it, and a
   typed value kept in an untyped place refused. Roc oracle:
   KavaTypingLocals. Texts are Typing_texts'. *)

val numeric_shape : Known.known -> Kava_types.shape option
val literal_written :
  Typing_state.t ->
  variable:Binding.t ->
  local:string ->
  text:string ->
  at:Typing_state.position -> (unit -> Known.known) -> Known.known
val declared_place : Typing_state.t -> Binding.t -> Typing_state.position option
val own_local_refusal :
  Typing_state.t ->
  local:string ->
  variable:Binding.t ->
  typed:string -> known:Known.known -> text:string -> string
type written_as = Writes of string | Itself
val local_held :
  Typing_state.t ->
  local:string ->
  variable:Binding.t ->
  shape:Kava_types.shape ->
  known:Known.known ->
  text:string ->
  written_as:written_as ->
  is_division:bool -> at:Lexer.source_position -> unit
val inferred_written :
  Typing_state.t ->
  local:string ->
  variable:Binding.t ->
  shape:Kava_types.shape ->
  known:Known.known -> text:string -> at:Lexer.source_position -> unit
val join : Known.known -> Known.known -> Known.known
val kept_in_local :
  Typing_state.t ->
  variable:Binding.t ->
  local:string ->
  known:Known.known -> at:Lexer.source_position -> unit
val kept_typed :
  Typing_state.t ->
  known:Known.known ->
  text:(unit -> string) ->
  place:Known.untyped_place -> at:(unit -> Lexer.source_position) -> unit
val joined_kept :
  Typing_state.t ->
  side:Ast.expression ->
  known:Known.known ->
  other:Ast.expression ->
  other_known:Known.known ->
  joined:Known.known ->
  operator:Known.join_operator ->
  start_place:(Ast.expression -> Lexer.source_position) -> unit
