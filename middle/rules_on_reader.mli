val claims_measured : Reader_facts.t -> Tree_types.t -> Resolve.resolved_program -> (unit, Refusal.t) result

val ghosts_kept_apart : Reader_facts.t -> (unit, Refusal.t) result

val enforced_only : Reader_facts.t -> Refusal.rule -> (unit, Refusal.t) result
