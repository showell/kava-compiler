(* The typing walk (Roc oracles: KavaTypingExpressions,
   KavaTypingDeclarations, KavaTypingStatements, KavaTypingFunctions): one
   recursive knot over expressions, declarations, statements and bodies.
   One walk (C7): a want known before an expression is walked is passed
   down, and a literal whose type its sibling decides is typed by `settle`,
   which visits only its literal part, once. *)

(* The program walked: its statements, then each function body at the end
   of the body it is written in. *)
val program : Typing_state.t -> Ast.program -> unit

(* How many nodes the walk has stepped down to find an expression's first
   place, since the program started: the growth tests' count, since a
   place found at every level of a spine costs time and no words. *)
val place_steps_taken : unit -> int
