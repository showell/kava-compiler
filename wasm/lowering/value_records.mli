type t

val none : t

val widest : int

val of_program : Kava_program.read -> Program_facts.t -> t

val is_value_kind : t -> Value_kind.t option -> bool

val record_kind : t -> Ast.expression -> Value_kind.t option

val is_flat_binding : t -> Binding.t -> bool

val is_flat_result : t -> Binding.t -> bool

val answers_slots : t -> Program_facts.top_function -> bool

val is_flat_form : t -> Ast.expression -> bool

val is_inline_array : t -> Value_kind.t option -> bool

val is_boxed : t -> Ast.expression -> bool

val boxed_values : t -> (Ast.expression * Value_kind.t) list

val is_flat_literal : t -> Ast.expression -> bool

val dump : t -> string

val escapes_answers : t -> Escapes.backend_answers
