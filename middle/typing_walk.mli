(* The typing walk (Roc oracles: KavaTypingExpressions,
   KavaTypingDeclarations, KavaTypingStatements, KavaTypingFunctions): one
   recursive knot over expressions, declarations, statements and bodies.
   One walk (C7): a want known before an expression is walked is passed
   down, and a literal whose type its sibling decides is typed by `settle`,
   which visits only its literal part, once. A form not yet ported raises
   Typing_state.Walk_awaited. *)

(* The program walked: its statements, then each function body at the end
   of the body it is written in. *)
val program : Typing_state.t -> Ast.program -> unit
