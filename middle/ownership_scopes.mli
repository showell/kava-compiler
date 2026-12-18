(* What a scope or a function declares before the ownership rules walk it:
   its owned names and declared functions, a function's held parameters,
   and the items a loop or a callback is lent. Roc oracle:
   KavaOwnershipScopes (kava/roc/KavaOwnershipScopes.roc). A scope is its
   node's base and names (F7); the walk enters it by
   Ownership_paths.scope_entered. *)

(* The scope a node opens: its base and its names' count. *)
val scope : Binding.t -> string list -> Ownership_paths.scope

(* The flow with a scope's owned declarations tracked and its declared
   functions' holds known, before its first statement. *)
val hoisted_flow : Ast.statement list -> Ownership_paths.flow -> Ownership_paths.flow

(* A function's parameters as the reader holds them, or, for a class's
   maker (Class_desugaring's `C`, which writes no hold of its own), its
   constructor's written ones, past its `this`. *)
val parameters_known : 'name Ast.function_shape -> Ownership_paths.walk -> Ownership_facts.parameters option

(* The flow with each held parameter of a function tracked, owned by the
   function, given the reader's holds and types for it and the items it is
   lent, if it is a callback over a held container's; a parameter written
   bare is tracked only as such an item. *)
val parameters_tracked :
  'name Ast.function_shape -> Ownership_facts.parameters option -> Ownership_holds.visiting option -> Ownership_paths.flow -> Ownership_paths.flow

(* A pattern's names declared as items lent by [container], each of the type
   it takes apart of [shape], but those that are values. *)
val items_declared :
  Ast.pattern -> container:Ownership_paths.container -> shape:Kava_types.shape option -> Ownership_paths.flow -> Ownership_paths.flow
