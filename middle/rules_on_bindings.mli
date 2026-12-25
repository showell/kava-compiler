val defaults_held : Bindings_facts.t -> (unit, Refusal.t) result

val own_calls : Bindings_facts.t -> (string * Source_position.t) list

val calls_held : Bindings_facts.t -> (string * Source_position.t) list -> (unit, Refusal.t) result

val builtins_kept : Bindings_facts.t -> Receiver_kinds.t -> (unit, Refusal.t) result


val block_functions_held : Bindings_facts.t -> (unit, Refusal.t) result
