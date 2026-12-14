(* The linearity guard's one counter (heap_store.ml, machine.ml): every
   store and machine an operation gives takes the next generation from it,
   so no two share one. The guard goes when the machine and the store
   become mutable (P3, P6). *)

let generations = ref 0

let next_generation () : int =
  incr generations;
  !generations
