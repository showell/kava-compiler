(* Roc's `==` on a pair: item by item, each by its own equality, left to
   right; both equal is equal. A caller passes each item's equality, as it
   passes Rlist.equal its items'. *)

let equal2 ~eq1 ~eq2 (a1, a2) (b1, b2) = eq1 a1 b1 && eq2 a2 b2
