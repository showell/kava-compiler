type step = Field of string | Item

type reach = Paths of (Binding.t * step list) list | Undecided

val reached : Ast.expression -> reach

val roots : Ast.expression -> Binding.t list

type change = { at : Lexer.source_position; done_at : int; what : string }

val called_method : Ast.expression -> (Ast.expression * string * Lexer.source_position) option

type judged = {
  argument_hold : Lexer.source_position -> Kava_types.hold;
  item_roots : Binding.t -> Binding.t list;
  program_method_changes : string -> bool;
  may_change_bare : callee:Ast.expression -> number:int -> bool;
}

val flow_judged : Ownership_paths.flow -> judged

val through_items : judged -> Ownership_paths.flow -> judged

val changes : frozen:Binding.t * step list -> judged:judged -> Ast.statement list -> change list

val root_handed : root:Binding.t -> argument_hold:(Lexer.source_position -> Kava_types.hold) -> Ast.statement list -> (Lexer.source_position * string) option

val walked_dropped : walked:Binding.t * step list -> Ast.statement list -> (Lexer.source_position * string) option

type live_change = { change : change; item : string; used_at : Lexer.source_position }

val live_change : items:Binding.t list -> changes:change list -> Ast.statement -> live_change option
