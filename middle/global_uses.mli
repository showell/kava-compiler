type t

val top_level_variables : Ast.program -> Binding.t list

val of_program : Ast.program -> t

val named : t -> Binding.t list

val is_named : t -> Binding.t -> bool

val is_given_new_value : t -> Binding.t -> bool

val function_names : t -> function_binding:Binding.t -> Binding.t list

val function_reads : t -> function_binding:Binding.t -> Binding.t -> bool

val function_gives_new_value : t -> function_binding:Binding.t -> Binding.t -> bool
