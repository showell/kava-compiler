(* A local declaration's identity: binding.mli says what it is. *)

type t = int

let unminted = -1
let first = 0

let nth base index =
  if base < 0 then invalid_arg "Binding.nth: an unminted base"
  else if index < 0 then invalid_arg "Binding.nth: a negative index"
  else base + index

let compare = Int.compare
let to_int binding = binding
