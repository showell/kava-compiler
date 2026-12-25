val writes_refused : Reader_facts.t -> 'w Ast.source_written_program -> (unit, Refusal.t) result

val expects_read_only : Reader_facts.t -> Ast.written_program -> (unit, Refusal.t) result
