(* The target's int, as a float bound: the one home of the int's width for
   a float turned into an int. OCaml's int has 63 bits natively, 32 under
   js_of_ocaml and 31 under wasm_of_ocaml (Sys.int_size); a whole float
   from -2^(n-1) up to but not 2^(n-1) is an int there, exactly, and past
   that the library crashes (Crash.past_63_bits), never wraps. *)

(* 2^(n-1), the first whole float past max_int; -2^(n-1) is min_int. *)
let float_past_max = Float.ldexp 1.0 (Sys.int_size - 1)

(* Whether the whole float [x] is an int on this target. *)
let holds (x : float) = x >= -.float_past_max && x < float_past_max
