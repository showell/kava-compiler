(* The ownership rules' check that an `expect` only reads, made on its
   tokens alone. Roc oracle: KavaOwnershipExpects
   (kava/roc/KavaOwnershipExpects.roc). *)

(* Each `expect` only reads, so what it states never changes the program
   around it: no assignment (`=`, `+=` and the rest), no `++` or `--`, no
   `own` or `inout`, and no call of a method that changes its receiver. A
   write anywhere inside it is refused, at its token. *)
val expects_read_only : Reader_facts.t -> (unit, Refusal.t) result
