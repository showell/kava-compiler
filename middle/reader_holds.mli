(* `own`, `lent` and `inout` before a call's argument, and `own` after an
   assignment's `=` or before a declaration: their edits in both modes, the
   use and hold they record, and the refusal of one before a literal or a
   `(`. Roc oracle: KavaReaderHolds (kava/roc/KavaReaderHolds.roc). A `lent`
   argument reads an expression, so the grammar reads it and calls
   [lent_marked]. *)

(* Whether `own`, `lent` or `inout` ([word]) here stands before an array or
   object literal or a `(`, and is no property's or function's name. *)
val is_held_opener : Reader_state.t -> string -> bool

(* The refusal of [word] before the literal or `(` the token [opener] opens. *)
val held_opener_fault : string -> Lexer.token_kind -> string

(* `own a` among a call's arguments, from `own`: strip mode deletes `own`; a
   checked build hands `a`'s value over and poisons `a`. *)
val handover : Reader_state.t -> unit

(* `= own a`, from `own`, read as a call's `own a` is. *)
val assigned_handover : Reader_state.t -> unit

(* `inout a` among a call's arguments, from `inout`: both modes delete it. *)
val lending_for_change : Reader_state.t -> unit

(* `own let` or `own const` here, of one name: `own` deleted in both modes, a
   `const` declared as a `let` in a checked build, the declaration marked
   owned; the reader stays at `own`. *)
val owned_marked : Reader_state.t -> unit

type held_word = Own | Lent | In_out | Unheld

(* The hold word at a call's argument here, with a name or a literal after
   it on its line. *)
val held_word : Reader_state.t -> held_word

(* Why `lent` stands outside a call's argument, its kind first: given a
   name by a declaration (ITEM_LOANS.md's R5a: kava can't name a loan yet,
   `not built yet:`), or returned, stored, written in a literal or used as
   an operand (R5b: `wrong:`). *)
val loan_outside_call_fault : Reader_state.t -> string

(* After `lent e`, from its keyword's token, `e` its tokens from [first] to
   here: strip mode deletes `lent`; a checked build passes a view of `e`
   that throws at any write, its fault naming [place]. *)
val lent_marked : Reader_state.t -> keyword:Tokens.index -> first:Tokens.index -> place:string -> unit
