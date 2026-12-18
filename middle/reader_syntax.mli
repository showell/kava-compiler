type stop =
  | Statement_end
  | Declarator_end
  | Element_end
  | Close
  | Colon
  | Clause_end
  | Where_end

val is_clause_word : Lexer.token_kind -> bool

val is_clause_start : Lexer.token_kind -> bool

val is_compound_assignment : string -> bool

val is_ghost_start : Lexer.token_kind -> bool

val is_callee_end : Lexer.token_kind -> bool

val misplaced_clause : string -> string

val statement_end : Reader_state.t -> unit

val ended_at : Reader_state.t -> Reader_state.ending

val skip_comma : Reader_state.t -> string -> unit

val is_stopped : Reader_state.t -> stop:stop -> first:Tokens.index -> bool

val is_arrow : Reader_state.t -> bool

val is_size_start : Reader_state.t -> bool
