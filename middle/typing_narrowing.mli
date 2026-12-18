module B = Typing_state.Bindings

type facts = string list B.t

type proof = { when_true : facts; when_false : facts }

val proves : Typing_state.t -> Ast.expression -> proof

val refined : facts -> facts -> facts

val joined : facts -> facts -> facts

val killed : facts -> Binding.t -> facts

val assigned : Ast.statement list -> Binding.t list
val assigned_in_expression : Ast.expression -> Binding.t list

val closure_written : Ast.statement list -> (Binding.t, unit) Hashtbl.t

val held_union : Typing_state.t -> Binding.t -> Kava_types.union option

val tags_now : Typing_state.t -> Binding.t -> Kava_types.union -> string list

val is_narrowable : Typing_state.t -> Binding.t -> bool
