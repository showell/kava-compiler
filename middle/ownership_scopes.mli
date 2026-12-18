val scope : Binding.t -> string list -> Ownership_paths.scope

val hoisted_flow : Ast.statement list -> Ownership_paths.flow -> Ownership_paths.flow

val parameters_known : 'name Ast.function_shape -> Ownership_paths.walk -> Ownership_facts.parameters option

val parameters_tracked :
  'name Ast.function_shape -> Ownership_facts.parameters option -> Ownership_holds.visiting option -> Ownership_paths.flow -> Ownership_paths.flow

val items_declared :
  Ast.pattern -> container:Ownership_paths.container -> shape:Kava_types.shape option -> Ownership_paths.flow -> Ownership_paths.flow
