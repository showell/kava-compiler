type proved = { typing : Typing_facts.t; traps : Trap.t list }

val proved_program :
  ?loans:int list -> ?bare_items:int list -> Reader_facts.t -> types:Tree_types.t -> Resolve.resolved_program -> written_methods:Bindings_facts.Names.t -> (proved, Refusal.t) result
