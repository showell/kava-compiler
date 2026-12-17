(* The typing walk's leaves: a literal with the type its place wants, a
   name read, an item read, and the type an untyped array's items agree
   on. Roc oracle: KavaTypingReads. *)

val item_read :
  Typing_state.t ->
  code:Ast.expression ->
  object_known:Known.known ->
  key:Ast.expression ->
  key_known:Known.known ->
  at:Trap.position -> span:Edits.span -> is_loan:bool -> Known.known
type agreed = Agreed of Kava_types.shape | Literals_alone | Disagreed
val agreed_item : Ast.element list -> Known.known list -> agreed
val literal :
  Typing_state.t ->
  at:Typing_facts.position ->
  value:float ->
  spelling:Lexer.spelling -> want:Known.want -> Known.known
val literal_local :
  Typing_state.t ->
  local:string ->
  variable:Binding.t -> want:Known.want -> Known.known
val name_read :
  Typing_state.t ->
  local:string ->
  slot:Ast.slot ->
  at:Lexer.source_position -> want:Known.want -> Known.known
val side_unknown :
  Ast.expression ->
  subject:Known.subject ->
  why:Known.unknowing -> Known.known
