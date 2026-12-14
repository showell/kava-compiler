(* The kind of value a method's receiver is known to be. Roc oracle:
   KavaBindings.receiver_kind and variable_kind
   (kava/roc/KavaBindings.roc:408-457), the rules' answer: an array or a
   string written out is one; a variable is one when it is a local (no
   parameter, no declared function), written at least once, and its every
   write gives an array or a string written out, or another such variable,
   all of one kind; a cycle of variables is Unknown. KavaLengths' answer,
   which differs on typed parameters, is U6's (the design's Q5). Each
   variable's kind is worked out once, by a loop over a stack, and kept. *)

type receiver_kind = Of_arrays | Of_texts | Unknown

type t

(* The kinds of a walk's variables, none worked out yet. *)
val table : Bindings_facts.t -> t

val receiver_kind : t -> Bindings_facts.receiver -> receiver_kind
