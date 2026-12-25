type steps = { lifted : Kava_program.read; counts : String_counts.t; tree : Counted_tree.program }

val steps : file:string -> Kava_program.read -> (steps, Facts_refusal.refusal) result

val of_read : file:string -> Kava_program.read -> (Counted_tree.program, Facts_refusal.refusal) result
