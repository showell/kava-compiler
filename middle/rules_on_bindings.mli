val defaults_held : Bindings_facts.t -> (unit, Refusal.t) result

val math_held : Bindings_facts.t -> (unit, Refusal.t) result

val own_calls : Bindings_facts.t -> (string * Lexer.source_position) list

val calls_held : Bindings_facts.t -> (string * Lexer.source_position) list -> (unit, Refusal.t) result

val builtins_kept : Bindings_facts.t -> Receiver_kinds.t -> (unit, Refusal.t) result

val arity_held : Bindings_facts.t -> Receiver_kinds.t -> (unit, Refusal.t) result

val block_functions_held : Bindings_facts.t -> (unit, Refusal.t) result
