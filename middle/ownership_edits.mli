(* The edits the ownership rules' findings make in the output. Roc oracle:
   KavaOutput.taken_edits (kava/roc/KavaOutput.roc). Live reads
   (KavaRules.live_reads) join this module with checked mode (U9-2). *)

(* Each `take` the ownership rules placed, by its `.` or `?.`, written as
   kava's method (Check_texts.take_method): `m.take(k)` as
   `m[$kava_take()](k)`, `m?.take(k)` as `m?.[$kava_take()](k)`, in their
   order. A `take` with no token at its dot, or no `(` after it, is kava's
   bug: Invalid_argument (the Roc's fault of kava's own, C4). *)
val take_edits : Tokens.t -> Ownership_facts.take list -> Edits.edit list
