(* An expression as a message names it: `xs[i + 1]`, `f(a, ...b)`, with a
   literal as `[...]`, `{ ... }`, `a template` or `a function`. Roc oracle:
   KavaTypingSyntax.text_of (kava/roc/KavaTypingSyntax.roc), with its
   number_text; the rest of that module is written with U4 and U5. *)

val spelling : Ast.expression -> string

(* An assignment's target as a message names it, `xs[i]`, `p.x`, `n`:
   KavaTypingSyntax.target_text. *)
val target_spelling : Ast.target -> string

(* A binary operator as written: `+`, `>>>`. *)
val operator_spelling : Ast.binary_operator -> string

(* A number as [spelling] spells it, which is not JavaScript's: a whole
   number under 2^64 in all its digits (2^63 as 9223372036854775808), any
   other as Roc's F64.to_str (`0.5`, `1e-7`, `1.8446744073709552e19`, `inf`). *)
val number_text : float -> string
