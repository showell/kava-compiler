val blanked_text : Reader_facts.t -> string

val vm_text : Reader_facts.t -> string

val parsed_blanked : Reader_facts.t -> (Resolve.js_resolved_program, Refusal.t) result

val parse_blanked : Reader_facts.t -> (Resolve.resolved_program, Refusal.t) result

val found : Reader_facts.t -> Tree_types.t -> Resolve.resolved_program -> uses:Global_uses.t -> (Ownership_facts.found, Refusal.t) result

val found_with_spends :
  Reader_facts.t -> Tree_types.t -> Resolve.resolved_program -> uses:Global_uses.t -> (Ownership_facts.found * (Binding.t * int) list, Refusal.t) result
