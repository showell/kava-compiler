(* Roc's crash, and the port's own refusals. *)

(* Raised wherever Roc crashes, and wherever the port refuses something Roc
   does, so that no transpiled program continues after it. *)
exception Crash of string

let crash reason = raise (Crash reason)

(* Roc's U64 and I64 are 64 bits wide, but OCaml's int has 63. A value that
   would not fit in 63 bits is refused, never wrapped, but for a transpiled
   U64 or I64 literal past 2^62 - 1, which the transpiler writes raw
   (the `Integer` case of the deleted transpiler's translate.ml, in git history at f490236): OCaml reads a decimal 2^62
   as min_int and wraps a hex literal up to 2^63 - 1 silently
   (docs/builtins.md, "Open decision for the backends"). *)
let past_63_bits what = crash (what ^ ": past 63 bits: not supported by the port yet")

(* Something Roc accepts that the port does not handle yet. *)
let unsupported what = crash (what ^ ": not supported by the port yet")
