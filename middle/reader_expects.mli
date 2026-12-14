(* The rules of a top-level `expect e;` that need no expression read: where
   an `expect` may stand, the refusal of one misplaced or used as a name,
   and the line an `expect` with no `;` would swallow. Roc oracle:
   KavaReaderExpects (kava/roc/KavaReaderExpects.roc); the grammar reads
   the statement itself. *)

(* Whether the token after `expect` starts the expression it states. *)
val is_expect_start : Lexer.token_kind -> bool

(* The refusal of an `expect` here that isn't a top-level statement. *)
val refuse_misplaced : Reader_state.t -> 'a

(* The first token from [first] to here that starts a line outside every
   bracket with `(`, `[`, `+`, `-` or a template, which JavaScript joins to
   the line before. *)
val joined_line : Reader_state.t -> first:Tokens.index -> Tokens.index option

(* A refusal at the first `expect` read as no top-level `expect e;` (one
   after `.` or `?.` is a property's, JavaScript's own). Run after the
   statements, so a statement's fault comes first. *)
val check_kept_apart : Reader_state.t -> unit
