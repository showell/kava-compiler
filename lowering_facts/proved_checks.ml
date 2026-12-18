type t = { arrays : Constant_arrays.t; ranges : Range_facts.t; products : Small_products.t; census : Trap_census.census }

let of_program ~file ~(calls : Call_graph.t) (facts : Program_facts.t) (read : Kava_program.read) : t =
  let statements = read.compilers_tree.statements in
  let arrays = Constant_arrays.of_program facts calls statements in
  let ranges = Range_facts.of_program facts ~arrays statements in
  let products = Small_products.of_statements ranges statements in
  let census = Trap_census.census_of_traps ~messages:(Trap_texts.messages ~file read.typed.ruled.owned.reader.tokens) ~products ~ranges read.program_traps in
  { arrays; ranges; products; census }
