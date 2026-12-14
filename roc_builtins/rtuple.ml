(* Roc's `==` on a pair (docs/builtins.md, "Tuples"): item by item, each by
   its own equality, left to right; both equal is equal. Derived equalities
   (the deleted transpiler's equality.ml, in git history at f490236) pass each item's equality, as they pass
   Rlist.equal its items'. *)

let equal2 ~eq1 ~eq2 (a1, a2) (b1, b2) = eq1 a1 b1 && eq2 a2 b2
