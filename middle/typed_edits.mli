val strip_edits : Tokens.t -> Trap.t list -> Edits.edit list

val search_edits : Tokens.t -> Lexer.source_position list -> Edits.edit list
