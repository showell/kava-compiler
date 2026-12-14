(* The ownership rules' check that an `expect` only reads, made on its
   tokens and, for a method call, on the program's tree. Roc oracle:
   KavaOwnershipExpects (kava/roc/KavaOwnershipExpects.roc), which reads a
   method call from its tokens alone (`.` or `?.`, a name, `(`), so passes
   `q.push?.(2)` and `q["push"](2)`; this check refuses every form. *)

(* Each `expect` only reads, so what it states never changes the program
   around it: no assignment (`=`, `+=` and the rest), no `++` or `--`, no
   `own` or `inout`, and no call of a method that changes its receiver, in
   any form (`q.push(2)`, `q?.push(2)`, `q.push?.(2)`, `q["push"](2)`,
   `(q.push)(2)`), nor of a method by a computed key (`q[k](2)`), which
   can't be shown not to. A write anywhere inside it is refused, at its
   first token in the text. [program] is the reader's text parsed with each
   `expect` read as code (Ownership.parse_blanked, Expects_as_code). *)
val expects_read_only : Reader_facts.t -> Ast.program -> (unit, Refusal.t) result
