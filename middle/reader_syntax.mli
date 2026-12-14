(* The reader's vocabulary: the token shapes it tests a place by, and where
   an expression, a statement or a list's item ends by JavaScript's
   line-break rules. Roc oracle: KavaReaderSyntax
   (kava/roc/KavaReaderSyntax.roc); its plain word lists are Reader_words'. *)

(* Where an expression stops: at what its enclosing statement or bracket
   ends with. Every stop is at a closing bracket, a `;` or the end. *)
type stop =
  | Statement_end
  | Declarator_end
  | Element_end
  | Close
  | Colon
  | Clause_end
  | Where_end

(* `requires`, `ensures` or `cost`. *)
val is_clause_word : Lexer.token_kind -> bool

(* Whether a token can start the expression after a clause's word on its
   line: a name (no infix word), a literal, a template, `!` or `~`. *)
val is_clause_start : Lexer.token_kind -> bool

(* A compound assignment's operator, `+=` to `??=`. *)
val is_compound_assignment : string -> bool

(* Whether a `ghost` followed on its line by this token starts a ghost. *)
val is_ghost_start : Lexer.token_kind -> bool

(* Whether a `(` after this token opens a call's arguments. *)
val is_callee_end : Lexer.token_kind -> bool

(* Where a clause's word goes instead of where a statement goes. *)
val misplaced_clause : string -> string

(* Past a statement's end: its `;`, or nothing where JavaScript would insert
   one; else a refusal. *)
val statement_end : Reader_state.t -> unit

(* How the statement that ended before here ended. *)
val ended_at : Reader_state.t -> Reader_state.ending

(* Past the `,` after a list's item; at the list's [closer], nothing; else
   a refusal. *)
val skip_comma : Reader_state.t -> string -> unit

(* Whether the expression that started at [first] stops here. *)
val is_stopped : Reader_state.t -> stop:stop -> first:Tokens.index -> bool

(* Whether the `(` here opens an arrow function's parameters. *)
val is_arrow : Reader_state.t -> bool

(* Whether the `size` here starts a size generator, `size name(`. *)
val is_size_start : Reader_state.t -> bool
