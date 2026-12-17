(* A refusal's kind (docs/LANGUAGE.md section 3, "Refusals say their
   kind"; docs/ITEM_LOANS.md's kinds 1, 2 and 4): a fact the program left
   out (an annotation or an ownership word to write), a part of the
   compiler not built yet, or code or a claim that is wrong. A message
   written since that decision starts with its kind's words; the sweep
   gives the older ones theirs. Refusal.t (C4) is frozen, so the kind is
   in the text. *)

type kind = Fact_left_out | Unbuilt | Wrong

(* [why] after its kind's words: `fact left out: `, `not built yet: ` or
   `wrong: `. *)
val said : kind -> string -> string
