val checked_classes : Reader_facts.t -> Resolve.resolved_program -> (Class_table.t, Refusal.t) result

val classes_named : Kava_types.shape -> string list

val function_types : Reader_facts.signature -> Typing_shapes.function_types
