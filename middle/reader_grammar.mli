(* The reader's recursive descent: every statement, declaration, pattern,
   expression, function, clause, loop, class, ghost and `size` generator,
   each read by the others, so one module. Roc oracle: KavaReaderGrammar
   (kava/roc/KavaReaderGrammar.roc). What each reads without reading
   another is in the Reader_* modules beside it. *)

(* One statement from here. *)
val statement : Reader_state.t -> unit

(* Past an expression, as far as [stop] says it goes. *)
val expression : Reader_state.t -> Reader_syntax.stop -> unit
