val is_expect_start : Lexer.token_kind -> bool

val refuse_misplaced : Reader_state.t -> 'a

val joined_line : Reader_state.t -> first:Tokens.index -> Tokens.index option

val check_kept_apart : Reader_state.t -> unit
