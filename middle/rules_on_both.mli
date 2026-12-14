(* KavaScript's static rules judged on the reader's facts and the bindings
   walk's together: a name the reader met, at its token, stands for the
   binding the tree gives it there (Bindings_facts.name_binding). Each
   gives the first broken one, a refusal at its token. Roc oracle:
   KavaRules' handovers_held and early_calls_held
   (kava/roc/KavaRules.roc:356-401, :622-847). *)

(* Each `own x` that hands over a `const`, in the reader's order, refused at
   [Handovers]: an owned `const` can't be poisoned. The `x` is the binding
   the name stands for there, not any `const` of its name in the program. *)
val handovers_held : Reader_facts.t -> Bindings_facts.t -> (unit, Refusal.t) result

(* A top-level read of a declared function (its call, or its name handed
   on) refused at [Early_calls] when it comes before a top-level `const`
   the function reads, directly or through the functions it calls:
   JavaScript throws there. A read counts only where its name stands for a
   binding of the program's own scope, so a parameter, a local or a
   block's name never hides one or stands for one. The first such read in
   the reader's order is refused, naming the earliest such `const` after
   it. *)
val early_calls_held : Reader_facts.t -> Bindings_facts.t -> (unit, Refusal.t) result
