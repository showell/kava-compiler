module S = Reader_state

let is_drafted (sized_class : Reader_facts.sized_class) : bool =
  match sized_class with Cubic -> true | Logarithmic | Linear | Linearithmic | Quadratic -> false

let enforced_spellings =
  "`cost constant`, `cost logarithmic(size)`, `cost linear(size)`, `cost linearithmic(size)` or `cost quadratic(size)`"

let classes_named lead = lead ^ ": write " ^ enforced_spellings

let cut_claim st ~first ~past ~side ~is_in_tree =
  let tokens = S.tokens st in
  let start = Tokens.start_offset tokens first in
  let stop = Tokens.end_offset tokens (Tokens.previous past) in
  let cut = Edits.deletion (S.text st) { start; stop } side in
  if is_in_tree then S.add_vm_cuts st [ cut ] else S.add_cuts st [ cut ]

let ported_spelling claim size =
  let sized word = "`cost " ^ word ^ "(" ^ size ^ ")`" in
  match claim with
  | "1" -> "`cost constant`"
  | "n" -> sized "linear"
  | "n^2" | "n\xc2\xb2" | "n * n" -> sized "quadratic"
  | "log n" -> sized "logarithmic"
  | "n log n" -> sized "linearithmic"
  | "n^3" | "n\xc2\xb3" -> sized "cubic"
  | _ -> enforced_spellings
