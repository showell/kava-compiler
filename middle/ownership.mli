type expects = Expects_as_code | Expects_cut

val blanked_text : Reader_facts.t -> expects -> string

val vm_text : Reader_facts.t -> string

val parse_blanked : Reader_facts.t -> expects -> (Resolve.resolved_program, Refusal.t) result

val found : Reader_facts.t -> Resolve.resolved_program -> uses:Global_uses.t -> (Ownership_facts.found, Refusal.t) result

val found_with_spends :
  Reader_facts.t -> Resolve.resolved_program -> uses:Global_uses.t -> (Ownership_facts.found * (Binding.t * int) list, Refusal.t) result
