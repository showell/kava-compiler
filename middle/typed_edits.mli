val strip_edits : Tokens.t -> Trap.t list -> Edits.edit list

val own_call_edits : Tokens.t -> (string * Lexer.source_position) list -> Edits.edit list
