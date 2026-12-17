(* B, the item loan `f(lent xs[k])` (docs/ITEM_LOANS.md, part B), its one
   home: an argument written `lent R` and a chain of `[e]` and `.f` with at
   least one `[e]` goes to a declared function's `lent` parameter, its root
   R held by the calling function (an owned local, an `own`, `inout` or
   `lent` parameter) or a loop's item (A4 freezes it), and nothing else in
   the call changes R (Ownership_freeze, and R given a new value or named by
   a closure). Each item read of an accepted loan is noted
   (Ownership_paths.add_loan), and so is each item read passed bare to a
   `lent` parameter (add_bare_item), for the type rules' R1. A path of
   fields alone (`lent p.pos`) is held to the root rule too (open question
   2). Check 2, a scalar lent, is C's D2 in the type rules. Refused, each
   with its kind and fix: R2, R3, R3o, R3i, R4, R7, R8, R9, R10. *)

val loan_met : callee:Ast.expression -> arguments:Ast.element list -> Ownership_paths.flow -> unit
