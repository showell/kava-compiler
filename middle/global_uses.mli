(* Global uses: what each top-level function names and writes of the
   program's top-level variables, the one home of the fact (its header
   says which forms count). *)

type t

(* The program's top-level variables, in its scope's order: the bindings
   of its scope that no top-level function declaration declares (the
   rule's one home). *)
val top_level_variables : Ast.program -> Binding.t list

(* The uses of [program]'s top-level functions, each walked once. *)
val of_program : Ast.program -> t

(* Every top-level variable some top-level function names (reads or gives
   a new value), in the order first met: functions in written order, each
   body in Tree_nodes' order. *)
val named : t -> Binding.t list

val is_named : t -> Binding.t -> bool

(* Whether some top-level function gives [binding] a new value (any of
   Local_writes' forms). *)
val is_given_new_value : t -> Binding.t -> bool

(* The top-level variables the function declared by [function_binding]
   names, in the order first met; none for a binding that declares no
   top-level function. *)
val function_names : t -> function_binding:Binding.t -> Binding.t list

(* Whether that function reads [binding] by name. *)
val function_reads : t -> function_binding:Binding.t -> Binding.t -> bool

(* Whether that function gives [binding] a new value. *)
val function_gives_new_value : t -> function_binding:Binding.t -> Binding.t -> bool
