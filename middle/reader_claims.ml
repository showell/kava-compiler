(* A `cost` claim's words. Roc oracle: KavaReaderClaims. *)

module S = Reader_state

type class_named = Constant_class | Sized of Reader_facts.sized_class

let class_named word =
  match word with
  | "constant" -> Some Constant_class
  | "logarithmic" -> Some (Sized Logarithmic)
  | "linear" -> Some (Sized Linear)
  | "linearithmic" -> Some (Sized Linearithmic)
  | "quadratic" -> Some (Sized Quadratic)
  | "cubic" -> Some (Sized Cubic)
  | _ -> None

let is_drafted (sized_class : Reader_facts.sized_class) : bool =
  match sized_class with Cubic -> true | Logarithmic | Linear | Linearithmic | Quadratic -> false

let is_cost_start st : bool =
  let is_named : bool = match (S.next_token st).kind with Name word -> not (Reader_words.is_infix_word word) | _ -> false in
  S.is_word st "cost" && S.is_next_on_line st && is_named

let enforced_spellings =
  "`cost constant`, `cost logarithmic(size)`, `cost linear(size)`, `cost linearithmic(size)` or `cost quadratic(size)`"

let classes_named lead = lead ^ ": write " ^ enforced_spellings

let has_comment_close text : bool =
  let rec from i = i + 1 < String.length text && ((text.[i] = '*' && text.[i + 1] = '/') || from (i + 1)) in
  from 0

let carry st ~first ~past ~side =
  let tokens = S.tokens st in
  let start = Tokens.start_offset tokens first in
  let stop = Tokens.end_offset tokens (Tokens.previous past) in
  if has_comment_close (String.sub (S.text st) start (stop - start)) then S.refuse_at st first "a carried addition can't hold `*/`";
  let cut = Edits.deletion (S.text st) { start; stop } side in
  S.add_edits st ~strip_cuts:[ cut ] ~checked_edits:[ Edits.insertion start "/* "; Edits.insertion stop " */" ]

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
