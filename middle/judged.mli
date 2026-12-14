(* Whether the type rules judge a program: it writes a type (a typed `let`
   or `const`, a typed parameter or result, a class's declared field), or
   names one of kava's conversions (Typing_shapes.reserved_names). One with
   neither is untyped: its calls' counts are Rules_on_bindings.arity_held's,
   and typing proves nothing of it. Roc oracle: KavaTyping.is_judged
   (kava/roc/KavaTyping.roc:104-113). Written in U4, since the arity step
   asks it; typing (U5) reads it from here. *)

val is_judged : Reader_facts.t -> bool
