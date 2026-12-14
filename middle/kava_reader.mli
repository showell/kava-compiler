(* A KavaScript program read: JavaScript as the subset writes it, with
   KavaScript's additions, read by recursive descent over its tokens, its
   additions' edits written for each output mode and its facts gathered for
   the rules. Roc oracle: KavaReader (kava/roc/KavaReader.roc), with the
   tokens step before it (KavaProgram.found_of's first two steps). *)

(* The program [text] from [file], read; or its first refusal, at the
   tokens or by the reader. The reader's order: the aliases are scanned
   before any statement (an alias's fault beats an earlier statement's),
   then the statements, then the check that every `expect` is a statement. *)
val read : file:string -> string -> (Reader_facts.t, Refusal.t) result

(* What [read] raises when the program is past what the machine holds (the
   stack or the heap ran out): kava's limit, never a refusal of the
   program, named so it doesn't escape as OCaml's own exception. *)
exception Crashed of string
