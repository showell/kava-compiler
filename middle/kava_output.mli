(* kava's own modes: the JavaScript each writes of a program the middle
   read. The one home of each mode's edit order (the U6-U9 design's
   section 1, U9). Roc oracle: KavaOutput.output_of
   (kava/roc/KavaOutput.roc). Strip mode only, so far (U9-1); checked,
   counted and test modes come at U9-2 to U9-5.

   It reads Kava_program.typed, which stops before the contracts (U7) and
   leaves out the static cost check (U6); U8's `read` takes its place when
   it is written. *)

(* Strip mode's text: the reader's strip cuts, the typed strip edits, the
   search edits, the take edits (in that order; ties at one byte keep it),
   every edit inside an `expect` dropped and each `expect` deleted; then
   kava's `take` (Check_texts.take_method) after the program when it
   places a take. Two edits that overlap are kava's bug: Invalid_argument. *)
val strip : Kava_program.typed -> string
