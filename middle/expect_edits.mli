(* What strip, checked and counted modes do with a program's `expect`
   statements: erase them. Roc oracle: KavaOutput.output_of's `is_inside`
   and `erased` (kava/roc/KavaOutput.roc), with KavaState's
   expect_statements. Test mode's checks (`expect_edits`) join this module
   at U9-5. *)

(* [edits] less each one inside an `expect`'s deletion (its bytes within
   the expect's bytes and the spaces its deletion takes; an insertion at
   either edge belongs to the code beside it), then each `expect` deleted
   whole with the spaces after it (both sides', when it stands alone on
   its line). *)
val erased : Reader_facts.t -> Edits.edit list -> Edits.edit list
