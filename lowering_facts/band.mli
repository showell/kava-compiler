type t = { tree : Counted_tree.program; census : Trap_census.census }

type steps = { lifted : Kava_program.read; counts : String_counts.t; census : Trap_census.census; tree : Counted_tree.program }

val steps : file:string -> Kava_program.read -> (steps, Facts_refusal.refusal) result

val of_read : file:string -> Kava_program.read -> (t, Facts_refusal.refusal) result
