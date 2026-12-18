(* A form the lowering's facts don't read, by name (their one refusal, the
   facts total over every program kava accepts): Escapes' and Liveness'
   forms no backend compiles yet (a function value, a spread, `new`, ...),
   and a node typing proves no shape for (Node_kinds). A backend reports it
   as a form it doesn't compile yet; wasm's Lower_refusals refuses each
   such form by its own name before any fact is asked. A fact that finds
   kava's own fault (typing's shape disagreeing with the rule) still
   fails as kava's bug. *)

exception Refused of string

let refuse what = raise (Refused what)
