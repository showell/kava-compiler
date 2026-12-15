(* KavaScript's static rules judged on the reader's facts and the bindings
   walk's together: a name the reader met, at its token, stands for the
   binding the tree gives it there (Bindings_facts.name_binding). Each
   gives the first broken one, a refusal at its token. Roc oracle:
   KavaRules.handovers_held (kava/roc/KavaRules.roc:356-401). The early
   calls rule, which the Roc judges beside it, reads the tree alone
   (Early_calls). *)

(* Each `own x` that hands over a `const`, in the reader's order, refused at
   [Handovers]: an owned `const` can't be poisoned. The `x` is the binding
   the name stands for there, not any `const` of its name in the program. *)
val handovers_held : Reader_facts.t -> Bindings_facts.t -> (unit, Refusal.t) result
