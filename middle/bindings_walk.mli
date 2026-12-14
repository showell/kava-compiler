(* The one pre-order walk of a resolved tree that gathers its bindings'
   facts (Bindings_facts): each variable's writes by its binding (F7, so no
   scope stack of its own), and the defaults, `Math` uses, builtin calls,
   member writes and `indexOfFrom` uses in the order the Roc's walk meets
   them. Roc oracle: KavaBindings.of and its walk
   (kava/roc/KavaBindings.roc:459-2141), the fields U4 reads. The walk is a
   loop over a stack of tasks, so no chain or list as long as the program
   deepens the OCaml stack, and each node is visited once. *)

val facts : Resolve.resolved_program -> Bindings_facts.t
