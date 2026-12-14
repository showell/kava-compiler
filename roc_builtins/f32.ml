(* Roc's F32, held as the OCaml float of its value: every single is a
   double exactly. Only what the VM calls (docs/builtins.md): Math.fround's
   `x.to_f32_wrap().to_f64()`. *)

type t = float

(* Exact: every single is a double. *)
let to_f64 (a : t) : float = a
