(* The facts every backend lowers a program's checks by, made in one
   place (the x86 IR review's F2): the constant arrays (Constant_arrays),
   the ranges proved from them (Range_facts), the products those ranges
   bound (Small_products), and the trap census over them (Trap_census,
   its messages Trap_texts'). Both backends call [of_program], so which
   checks are written and which are proved away is the same on every
   target, and a fact added here reaches them both. Its input is the
   program's call graph (Call_graph.of_program, a fact of the program:
   wasm passes the one its Inlining decided over, which is that same
   graph). *)

type t = { arrays : Constant_arrays.t; ranges : Range_facts.t; products : Small_products.t; census : Trap_census.census }

let of_program ~file ~(calls : Call_graph.t) (facts : Program_facts.t) (read : Kava_program.read) : t =
  let statements = read.compilers_tree.statements in
  let arrays = Constant_arrays.of_program facts calls statements in
  let ranges = Range_facts.of_program facts ~arrays statements in
  let products = Small_products.of_statements ranges statements in
  let census = Trap_census.census_of_traps ~messages:(Trap_texts.messages ~file read.typed.ruled.owned.reader.tokens) ~products ~ranges read.program_traps in
  { arrays; ranges; products; census }
